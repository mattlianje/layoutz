import java.io.OutputStream
import java.nio.charset.StandardCharsets.ISO_8859_1
import java.nio.file.{Files, Paths}
import java.util.concurrent.{LinkedBlockingQueue, TimeUnit}
import java.util.concurrent.atomic.AtomicLong
import scala.jdk.CollectionConverters._
import scala.jdk.OptionConverters._

final case class Memory(residentMiB: Double, peakMiB: Double)

final class Session private (process: Process) {
  private val term: OutputStream = process.getOutputStream
  private val written = new AtomicLong(0)
  private val chunks = new LinkedBlockingQueue[Int]

  private val reader = new Thread(() => {
    val in = process.getInputStream
    val buf = new Array[Byte](65536)
    var n = in.read(buf)
    while (n >= 0) {
      written.addAndGet(n)
      /* layoutz asks for the cursor position to get the screen size */
      if (new String(buf, 0, n, ISO_8859_1).contains("\u001b[6n"))
        press(s"\u001b[${Session.rows};${Session.cols}R")
      chunks.put(n)
      n = in.read(buf)
    }
    chunks.put(-1)
  })
  reader.setDaemon(true)
  reader.start()

  /* The program `script` started, once its shell has exec'd it */
  private lazy val pid: Long =
    process.toHandle.children.findFirst.toScala.map(_.pid).getOrElse(process.pid)

  /* Keep reading for secs seconds */
  def drain(secs: Double): Unit = {
    val deadline = Session.seconds() + secs
    var open = true
    while (open && Session.seconds() < deadline) open = readSome(deadline - Session.seconds())
  }

  /* True if anything shows up within secs */
  def waitForOutput(secs: Double): Boolean = readSome(secs)

  private def readSome(secs: Double): Boolean =
    Option(chunks.poll(math.max(1L, (secs * 1e6).toLong), TimeUnit.MICROSECONDS)).exists(_ >= 0)

  def press(keys: String): Unit =
    try { term.write(keys.getBytes(ISO_8859_1)); term.flush() }
    catch { case _: java.io.IOException => }

  def bytesWritten: Long = written.get

  /* utime + stime so far */
  def cpuSeconds: Double = {
    val stat = Files.readString(Paths.get(s"/proc/$pid/stat"))
    /* comm can have spaces in it, so split after the closing ")" */
    val fields = stat.substring(stat.lastIndexOf(')') + 2).split(' ')
    (fields(11).toDouble + fields(12).toDouble) / Session.clockTicks
  }

  def memory: Memory = {
    val status = Files.readAllLines(Paths.get(s"/proc/$pid/status")).asScala
    def kib(key: String) =
      status.collectFirst { case l if l.startsWith(key) => l.split("\\s+")(1).toDouble }.getOrElse(
        0.0
      )
    Memory(kib("VmRSS:") / 1024, kib("VmHWM:") / 1024)
  }

  /* Ctrl-C, then SIGKILL in case it didn't quit */
  private def stop(): Unit = {
    press("\u0003")
    drain(0.3)
    ProcessHandle.of(pid).toScala.foreach(_.destroyForcibly())
    process.destroyForcibly()
    process.waitFor()
  }
}

object Session {
  val (rows, cols) = (60, 200)

  /* Run program args on a rows x cols pty */
  def apply[A](program: String, args: String*)(body: Session => A): A = {
    val command = (program +: args).map(a => "'" + a.replace("'", "'\\''") + "'").mkString(" ")
    val builder =
      new ProcessBuilder(
        "script",
        "-qfec",
        s"stty rows $rows cols $cols; exec $command",
        "/dev/null"
      )
    /* same TERM for everyone */
    builder.environment.put("TERM", "xterm-256color")
    builder.environment.remove("COLORTERM")
    builder.redirectErrorStream(true)
    val session = new Session(builder.start())
    try body(session)
    finally session.stop()
  }

  def seconds(): Double = System.nanoTime / 1e9

  private lazy val clockTicks: Double =
    scala.sys.process.Process(Seq("getconf", "CLK_TCK")).!!.trim.toDouble
}
