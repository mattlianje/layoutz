package layoutz

import scala.concurrent.{Future, ExecutionContext}
import scala.io.Source
import scala.util.Try
import java.io.{PrintWriter, File}
import java.util.concurrent.CountDownLatch
import java.util.concurrent.atomic.AtomicBoolean

/* row and col are 0-based */
final case class MouseEvent(button: Int, row: Int, col: Int, press: Boolean) {
  import MouseEvent._

  def isWheel: Boolean = (button & Wheel) != 0

  def wheelDelta: Int = if ((button & Which) == 0) -1 else 1

  def isLeftPress: Boolean = press && (button & (Which | Modifiers | Motion | Wheel)) == 0
}

object MouseEvent {
  /* The button code's bits: which button (left 0, middle 1, right 2; for the wheel, up 0 and down
   * 1), then shift, meta and ctrl, then motion, then the wheel */
  private val Which = 3
  private val Modifiers = 4 | 8 | 16
  private val Motion = 32
  private val Wheel = 64
}

sealed trait InputEvent
object InputEvent {
  final case class KeyIn(key: Key) extends InputEvent
  final case class Mouse(event: MouseEvent) extends InputEvent

  /* the reply to Ansi.SIZE_PROBE */
  final case class Size(rows: Int, cols: Int) extends InputEvent
}

/** Commands represent side effects to execute. Commands don't execute immediately, but are returned
  * from init/update to be run by the runtime.
  */
sealed trait Cmd[+Msg]

object Cmd {
  def none[Msg]: Cmd[Msg] = CmdNone
  def exit[Msg]: Cmd[Msg] = CmdExit
  def halt(code: Int = 0): Cmd[Nothing] = CmdHalt(code)
  def batch[Msg](cmds: Cmd[Msg]*): Cmd[Msg] = CmdBatch(cmds.toList)

  implicit def stateWithNoCmd[State, Msg](state: State): (State, Cmd[Msg]) =
    (state, none[Msg])

  object file {
    def read[Msg](path: String, onResult: Either[String, String] => Msg): Cmd[Msg] =
      CmdFileRead(path, onResult)

    def write[Msg](
        path: String,
        content: String,
        onResult: Either[String, Unit] => Msg
    ): Cmd[Msg] =
      CmdFileWrite(path, content, onResult)

    def ls[Msg](path: String, onResult: Either[String, List[String]] => Msg): Cmd[Msg] =
      CmdFileLs(path, onResult)

    def cwd[Msg](onResult: Either[String, String] => Msg): Cmd[Msg] =
      CmdFileCwd(onResult)
  }

  object http {
    def get[Msg](
        url: String,
        onResult: Either[String, String] => Msg,
        headers: Map[String, String] = Map.empty
    ): Cmd[Msg] = CmdHttpGet(url, headers, onResult)

    def post[Msg](
        url: String,
        body: String,
        onResult: Either[String, String] => Msg,
        headers: Map[String, String] = Map.empty
    ): Cmd[Msg] = CmdHttpPost(url, body, headers, onResult)
  }

  object clipboard {
    def read[Msg](onResult: Either[String, String] => Msg): Cmd[Msg] =
      CmdClipboardRead(onResult)

    def write[Msg](content: String, onResult: Either[String, Unit] => Msg): Cmd[Msg] =
      CmdClipboardWrite(content, onResult)
  }

  def task[A, Msg](run: => A)(toMsg: Either[String, A] => Msg): Cmd[Msg] =
    CmdTask(() => Try(run).toEither.left.map(_.getMessage), toMsg)

  def fire(effect: => Unit): Cmd[Nothing] = CmdFire(() => effect)

  def afterMs[Msg](delayMs: Long, msg: Msg): Cmd[Msg] = CmdAfterMs(delayMs, msg)
  def showCursor: Cmd[Nothing] = CmdShowCursor
  def hideCursor: Cmd[Nothing] = CmdHideCursor
  def setTitle(title: String): Cmd[Nothing] = CmdSetTitle(title)
  def focus(name: String): Cmd[Nothing] = CmdFocus(name)
}

private case object CmdNone extends Cmd[Nothing]
private case object CmdExit extends Cmd[Nothing]
private case class CmdHalt(code: Int) extends Cmd[Nothing]
private case class CmdBatch[Msg](cmds: List[Cmd[Msg]]) extends Cmd[Msg]

private case class CmdFileRead[Msg](
    path: String,
    onResult: Either[String, String] => Msg
) extends Cmd[Msg]

private case class CmdFileWrite[Msg](
    path: String,
    content: String,
    onResult: Either[String, Unit] => Msg
) extends Cmd[Msg]

private case class CmdFileLs[Msg](
    path: String,
    onResult: Either[String, List[String]] => Msg
) extends Cmd[Msg]

private case class CmdFileCwd[Msg](onResult: Either[String, String] => Msg)
    extends Cmd[Msg]

private case class CmdHttpGet[Msg](
    url: String,
    headers: Map[String, String],
    onResult: Either[String, String] => Msg
) extends Cmd[Msg]

private case class CmdHttpPost[Msg](
    url: String,
    body: String,
    headers: Map[String, String],
    onResult: Either[String, String] => Msg
) extends Cmd[Msg]

private case class CmdClipboardRead[Msg](
    onResult: Either[String, String] => Msg
) extends Cmd[Msg]

private case class CmdClipboardWrite[Msg](
    content: String,
    onResult: Either[String, Unit] => Msg
) extends Cmd[Msg]

private case class CmdTask[A, Msg](
    task: () => Either[String, A],
    toMsg: Either[String, A] => Msg
) extends Cmd[Msg]

private case class CmdFire(effect: () => Unit) extends Cmd[Nothing]

private case class CmdAfterMs[Msg](delayMs: Long, msg: Msg) extends Cmd[Msg]
private case object CmdShowCursor extends Cmd[Nothing]
private case object CmdHideCursor extends Cmd[Nothing]
private case class CmdSetTitle(title: String) extends Cmd[Nothing]
private case class CmdFocus(name: String) extends Cmd[Nothing]

/** Subscriptions represent ongoing event sources. They declare what events your app is interested
  * in based on the current state.
  */
sealed trait Sub[+Msg]

object Sub {
  def none[Msg]: Sub[Msg] = SubNone
  def onKeyPress[Msg](handler: Key => Option[Msg]): Sub[Msg] = OnKeyPress(handler)
  def batch[Msg](subs: Sub[Msg]*): Sub[Msg] = SubBatch(subs.toList)
  /* The name of the focusable that just got focus */
  def onFocus[Msg](f: String => Msg): Sub[Msg] = OnFocus(f)

  object time {
    def everyMs[Msg](intervalMs: Long, msg: Msg): Sub[Msg] = OnTimeEveryMs(intervalMs, () => msg)
    def everyDynamicMs[Msg](intervalMs: Long, msgGenerator: () => Msg): Sub[Msg] =
      OnTimeEveryMs(intervalMs, msgGenerator)
    /* Every frame, with its time in seconds, for animation. The first comes as soon as it's
     * subscribed; drop it once things are still, and an idle app stops waking up */
    def everyFrame[Msg](f: Double => Msg): Sub[Msg] = OnFrame(f)
  }

  object file {
    def watch[Msg](path: String, onChange: Either[String, String] => Msg): Sub[Msg] =
      OnFileWatch(path, onChange)
  }

  object http {
    def pollMs[Msg](
        url: String,
        intervalMs: Long,
        onResponse: Either[String, String] => Msg,
        headers: Map[String, String] = Map.empty
    ): Sub[Msg] = OnHttpPollMs(url, intervalMs, headers, onResponse)
  }
}

private case object SubNone extends Sub[Nothing]

private case class OnKeyPress[Msg](handler: Key => Option[Msg])
    extends Sub[Msg]

private case class OnFocus[Msg](f: String => Msg) extends Sub[Msg]
private case class OnFrame[Msg](f: Double => Msg) extends Sub[Msg]

private case class OnTimeEveryMs[Msg](intervalMs: Long, msgGenerator: () => Msg)
    extends Sub[Msg]

private case class OnFileWatch[Msg](
    path: String,
    onChange: Either[String, String] => Msg
) extends Sub[Msg]

private case class OnHttpPollMs[Msg](
    url: String,
    intervalMs: Long,
    headers: Map[String, String],
    onResponse: Either[String, String] => Msg
) extends Sub[Msg]

private case class SubBatch[Msg](subs: List[Sub[Msg]]) extends Sub[Msg]

sealed trait Alignment
object Alignment {
  case object Left extends Alignment
  case object Center extends Alignment
  case object Right extends Alignment
}

private case class RuntimeConfig(
    inline: Boolean,
    quitKeys: Seq[Key],
    maxFps: Int,
    showQuitMessage: Boolean,
    quitMessage: String,
    clearOnExit: Boolean,
    alignment: Alignment
)

trait Terminal {
  def enterRawMode(): Unit
  def exitRawMode(): Unit
  def clearScreen(): Unit
  def clearScrollback(): Unit
  def hideCursor(): Unit
  def showCursor(): Unit
  def write(text: String): Unit
  def writeLine(text: String): Unit
  def flush(): Unit
  def readInput(): Int
  def readInputNonBlocking(): Option[Int]
  def close(): Unit
  def terminalWidth(): Int

  /* (rows, cols); rows are 0 when unknown, and then nothing is cut to fit */
  def terminalSize(): (Int, Int) = (0, terminalWidth())
}

sealed trait RuntimeError

case class TerminalError(message: String, cause: Option[Throwable] = None)
    extends RuntimeError

case class RenderError(message: String, cause: Option[Throwable] = None)
    extends RuntimeError

case class InputError(message: String, cause: Option[Throwable] = None)
    extends RuntimeError

/* Pure Scala terminal using stty for raw mode (zero dependencies) */
class SttyTerminal private () extends Terminal {
  private var originalStty = ""

  def enterRawMode(): Unit = {
    originalStty = stty("-g").trim
    stty("-echo -icanon -ixon min 1")
  }

  def exitRawMode(): Unit = if (originalStty.nonEmpty) stty(originalStty)
  def clearScreen(): Unit = esc("2J", "H")
  def clearScrollback(): Unit = esc("3J", "2J", "H")
  def hideCursor(): Unit = esc("?25l")
  def showCursor(): Unit = esc("?25h")
  /* One write per call, as UTF-8: a frame reaches the terminal whole, not a line at a time */
  def write(text: String): Unit = {
    val bytes = text.getBytes(java.nio.charset.StandardCharsets.UTF_8)
    System.out.write(bytes, 0, bytes.length)
  }
  def writeLine(text: String): Unit = write(text + "\n")
  def flush(): Unit = System.out.flush()
  def readInput(): Int = System.in.read()

  def readInputNonBlocking(): Option[Int] =
    try if (System.in.available() > 0) Some(System.in.read()) else None
    catch { case _: Exception => None }

  def close(): Unit = exitRawMode()

  def terminalWidth(): Int = terminalSize()._2

  /* From a cursor-position report, so no subprocess. Raw mode must be on and nothing else reading
   * stdin, or the reply is read as keys. Falls back to (0, 80). */
  override def terminalSize(): (Int, Int) = {
    write(Ansi.SIZE_PROBE)
    flush()
    val deadline = System.currentTimeMillis() + 100
    val sb = new StringBuilder
    var done = false
    while (!done && System.currentTimeMillis() < deadline)
      readInputNonBlocking() match {
        case Some('R') => done = true
        case Some(c)   => sb.append(c.toChar)
        case None      => Thread.sleep(2)
      }
    val resp = sb.toString
    resp.substring(resp.lastIndexOf('[') + 1).split(';').map(_.trim.toIntOption) match {
      case Array(Some(rows), Some(cols)) => (rows, cols)
      case _                             => (0, 80)
    }
  }

  private def esc(codes: String*): Unit = {
    write(codes.map(Ansi.CSI + _).mkString)
    flush()
  }

  /* The JVM can't set the tty's echo and line flags without JNI, so raw mode goes through stty.
   * Its stderr is dropped so a race at exit can't print "tcsetattr: Input/output error" */
  private def stty(args: String): String = {
    import scala.sys.process._
    try Seq("sh", "-c", s"stty $args < /dev/tty 2>/dev/null").!!
    catch { case _: Exception => "" }
  }

}

object SttyTerminal {

  def create(): Either[RuntimeError, SttyTerminal] =
    try Right(new SttyTerminal())
    catch {
      case ex: Exception =>
        Left(
          TerminalError(
            s"Failed to create terminal: ${ex.getMessage}",
            Some(ex)
          )
        )
    }

}

object KeyParser {
  import InputEvent.KeyIn

  private val UnknownEscape = KeyIn(Key.Unknown(27))

  /* Mouse reports and size replies read as Key.Unknown */
  def parse(input: Int, terminal: Terminal): Key = parseInput(input, terminal) match {
    case KeyIn(key) => key
    case _          => UnknownEscape.key
  }

  def parseInput(input: Int, terminal: Terminal): InputEvent = input match {
    case 27 => parseEscape(terminal)
    case c  => KeyIn(parseByte(c))
  }

  private def parseByte(input: Int): Key = input match {
    case '\n' | '\r'              => Key.Enter
    case '\t'                     => Key.Tab
    case 8 | 127                  => Key.Backspace
    case c if c >= 32 && c <= 126 => Key.Char(c.toChar)
    case c if c >= 1 && c <= 26   => Key.Ctrl((c + 64).toChar)
    case c                        => Key.Unknown(c)
  }

  private def nextByte(terminal: Terminal, timeoutMs: Int = 25): Option[Int] = {
    val deadline = System.nanoTime() + timeoutMs * 1000000L
    var b = terminal.readInputNonBlocking()
    while (b.isEmpty && System.nanoTime() < deadline) {
      Thread.sleep(1)
      b = terminal.readInputNonBlocking()
    }
    b
  }

  /* A lone ESC is told apart from a sequence only by nothing following it */
  private def parseEscape(terminal: Terminal): InputEvent =
    try
      nextByte(terminal) match {
        case Some('[') => parseCsi(terminal)
        case Some('O') => /* SS3: arrows in application cursor mode */
          KeyIn(nextByte(terminal).flatMap(b => cursorKey(b.toChar)).getOrElse(Key.Escape))
        case _ => KeyIn(Key.Escape)
      }
    catch { case _: Exception => KeyIn(Key.Escape) }

  private def cursorKey(c: Char): Option[Key] = c match {
    case 'A' => Some(Key.Up)
    case 'B' => Some(Key.Down)
    case 'C' => Some(Key.Right)
    case 'D' => Some(Key.Left)
    case 'H' => Some(Key.Home)
    case 'F' => Some(Key.End)
    case _   => None
  }

  private def parseCsi(terminal: Terminal): InputEvent =
    nextByte(terminal) match {
      case Some('<') => parseSgrMouse(terminal)
      case first =>
        val params = new StringBuilder
        var b = first
        while (b.exists(c => c < '@' || c > '~')) {
          params += b.get.toChar
          b = nextByte(terminal)
        }
        b.fold[InputEvent](KeyIn(Key.Escape))(end => csi(end.toChar, params.toString))
    }

  /* Modifiers (`1;5A`) are read past: Ctrl-Up is still Up */
  private def csi(end: Char, params: String): InputEvent = (end, params.split(';')) match {
    case ('~', ps) =>
      ps(0) match {
        case "1" | "7" => KeyIn(Key.Home)
        case "4" | "8" => KeyIn(Key.End)
        case "3"       => KeyIn(Key.Delete)
        case "5"       => KeyIn(Key.PageUp)
        case "6"       => KeyIn(Key.PageDown)
        case _         => UnknownEscape
      }
    case ('Z', _) => KeyIn(Key.ShiftTab)
    case ('R', Array(r, c)) =>
      (for { rows <- r.toIntOption; cols <- c.toIntOption } yield InputEvent.Size(rows, cols))
        .getOrElse(UnknownEscape)
    case _ => cursorKey(end).fold[InputEvent](UnknownEscape)(KeyIn(_))
  }

  /* ESC [ < button ; col ; row, then M on press or m on release; col and row from 1 */
  private def parseSgrMouse(terminal: Terminal): InputEvent = {
    val params = new StringBuilder
    var b = nextByte(terminal)
    while (b.exists(c => c != 'M' && c != 'm')) {
      params += b.get.toChar
      b = nextByte(terminal)
    }
    (b, params.toString.split(';').map(_.toIntOption)) match {
      case (Some(end), Array(Some(button), Some(col), Some(row))) =>
        InputEvent.Mouse(MouseEvent(button, row - 1, col - 1, press = end == 'M'))
      case _ => UnknownEscape
    }
  }
}

object input {

  /** Handle a key for a text field
    *
    * @param key
    *   The key that was pressed
    * @param fieldId
    *   Which field this is (0, 1, 2, etc.)
    * @param activeField
    *   Which field is currently active
    * @param currentValue
    *   The current text in the field
    * @return
    *   Some(newValue) if the key was handled, None if not
    *
    * Example:
    * {{{
    * case Key.Char(c) => input.handle(Key.Char(c), 0, state.activeField, state.name) match {
    *   case Some(newValue) => Some(UpdateName(newValue))
    *   case None => None
    * }
    * }}}
    */
  def handle(
      key: Key,
      fieldId: Int,
      activeField: Int,
      currentValue: String
  ): Option[String] = {
    if (activeField != fieldId) return None

    key match {
      case Key.Char(c)
          if c.isLetterOrDigit || c.isWhitespace ||
            "!@#$%^&*()_+-=[]{}|;':,.<>?/\\\"".contains(c) =>
        Some(currentValue + c)
      case Key.Backspace if currentValue.nonEmpty =>
        Some(currentValue.dropRight(1))
      case _ => None
    }
  }

}

/* File-loading wrapper around [[kittyImage]] */
object kitty {

  /** Load an image file and size it to a `cols` x `rows` cell footprint. PNG bytes are sent to the
    * terminal as-is..
    */
  def image(path: String, cols: Int, rows: Int, alt: String = ""): KittyImage = {
    val bytes = java.nio.file.Files.readAllBytes(java.nio.file.Paths.get(path))
    kittyImage(bytes, cols, rows, alt)
  }
}

/* Elm Architecture app: init, update, subscriptions, view */
trait LayoutzApp[State, Message] {
  def init: (State, Cmd[Message])
  def update(msg: Message, state: State): (State, Cmd[Message])
  def subscriptions(state: State): Sub[Message]
  def view(state: State): View[Message]

  def run: State = run()

  /* Returns the model the app ended with */
  def run(
      inline: Boolean = false,
      quitKeys: Seq[Key] = Seq(Key.Ctrl('Q')),
      maxFps: Int = 60,
      showQuitMessage: Boolean = false,
      quitMessage: String = "Press Ctrl+Q to quit",
      clearOnExit: Boolean = true,
      alignment: Alignment = Alignment.Left,
      terminal: Option[Terminal] = None,
      executionContext: Option[ExecutionContext] = None
  ): State = {
    val config = RuntimeConfig(
      inline,
      quitKeys,
      maxFps,
      showQuitMessage,
      quitMessage,
      clearOnExit,
      alignment
    )
    LayoutzRuntime.run(this, config, terminal, executionContext) match {
      case Right(state)                => state
      case Left(TerminalError(msg, c)) => throw new IllegalStateException(msg, c.orNull)
      case Left(RenderError(msg, c))   => throw new IllegalStateException(msg, c.orNull)
      case Left(InputError(msg, c))    => throw new IllegalStateException(msg, c.orNull)
    }
  }
}

private object LayoutzRuntime {

  def run[S, M](
      app: LayoutzApp[S, M],
      config: RuntimeConfig,
      terminal: Option[Terminal] = None,
      executionContext: Option[ExecutionContext] = None
  ): Either[RuntimeError, S] =
    terminal.orElse(SttyTerminal.create().toOption) match {
      case Some(t) =>
        Right(
          try new RuntimeInstance(
              app,
              config,
              t,
              executionContext.getOrElse(ExecutionContext.global)
            ).run()
          finally t.close()
        )
      case None => Left(TerminalError("Failed to initialize terminal"))
    }

  /* Three threads, because each waits on something different: input blocks reading the tty,
   * render sleeps until the model changes, ticks sleep until a subscription is due. They share the
   * model under stateLock and the terminal under outputLock.
   *
   * Keys don't draw as they come: they can arrive faster than frames, so render takes the latest
   * model and skips the ones in between. */
  private class RuntimeInstance[State, Message](
      app: LayoutzApp[State, Message],
      config: RuntimeConfig,
      terminal: Terminal,
      executionContext: ExecutionContext
  ) {
    @volatile private var currentState: State = _
    @volatile private var shouldContinue = true
    private val stateLock = new Object()

    /* Full screen draws on the alternate screen and diffs cell by cell; inline rewrites its rows
     * under whatever was printed before it */
    private val fullScreen = !config.inline

    /* Read before the input thread starts, then from its replies to the probe sent on resize */
    @volatile private var termRows = 0
    @volatile private var termCols = 80
    private val resized = new AtomicBoolean(false)

    /* The render thread waits on `wake` until `dirty`; the tick thread on `tickWake` until its
     * next deadline or a model change */
    private val wake = new Object()
    private var dirty = true /* guarded by wake */
    private val tickWake = new Object()
    @volatile private var modelVersion = 0L

    /* Held by every terminal write, so frames, commands and teardown never interleave */
    private val outputLock = new Object()
    private val stopped = new CountDownLatch(1)
    private val cleanedUp = new AtomicBoolean(false)
    private var stopResize: () => Unit = () => ()

    /* What was last written: its grid in full screen (and a spare one to paint the next frame
     * into), its text and height inline */
    private var shown: Screen.Canvas = null
    private var spare: Screen.Canvas = null
    private var last: Drawn[Message] = null
    private var inlineLines = 0

    /* Mouse reporting is on only while the screen has handlers, so other apps keep selection */
    private var mouseOn = false

    /* Clicks go to the frame on screen, since that's what was clicked. Keys and the wheel go to
     * the latest frame, so in a burst each builds on the last: a viewport keeps scrolling from
     * where it got to */
    @volatile private var onScreen: Drawn[Message] = Drawn("")
    @volatile private var latest: Frame = null

    /* Kept on a focusable that's on screen: the first, when the focused one is gone */
    @volatile private var focus: Option[String] = None

    private def setFocus(name: String): Unit = {
      val changed = stateLock.synchronized {
        val was = focus
        focus = Some(name)
        !was.contains(name)
      }
      if (changed) {
        markDirty()
        getSubs.collect { case OnFocus(f) => f(name) }.foreach(updateState)
      }
    }

    private def markDirty(): Unit = wake.synchronized { dirty = true; wake.notifyAll() }

    private def stop(): Unit = {
      shouldContinue = false
      stopped.countDown()
      wake.synchronized(wake.notifyAll())
      tickWake.synchronized(tickWake.notifyAll())
    }

    private def output(text: String): Unit = outputLock.synchronized {
      terminal.write(text)
      terminal.flush()
    }

    /* Puts the terminal back if the JVM dies before cleanup (Ctrl-C, kill, an uncaught error).
     * Otherwise the cursor stays hidden and the tty stays raw */
    private val shutdownHook = new Thread(
      () =>
        try {
          /* Stop the loops first so they don't spew read errors while we tear down */
          stop()
          cleanup()
        } catch { case _: Throwable => () },
      "layoutz-cleanup"
    )

    def run(): State = {
      initialize()
      java.lang.Runtime.getRuntime.addShutdownHook(shutdownHook)
      val renderThread = new Thread(() => runRenderLoop(), "LayoutzRender")
      val tickThread = new Thread(() => runTickLoop(), "LayoutzTick")
      val inputThread = new Thread(() => runInputLoop(), "LayoutzInput")
      renderThread.setDaemon(true)
      tickThread.setDaemon(true)
      inputThread.setDaemon(true)
      renderThread.start(); tickThread.start(); inputThread.start()

      try stopped.await()
      catch { case _: InterruptedException => () }
      finally {
        stop()
        /* let a frame being written finish before tearing down */
        renderThread.join(200)
        cleanup()
        /* Hook no longer needed; ignore if a shutdown is already underway. */
        try java.lang.Runtime.getRuntime.removeShutdownHook(shutdownHook)
        catch { case _: Throwable => () }
      }
      stateLock.synchronized(currentState)
    }

    private def initialize(): Unit = {
      terminal.enterRawMode()
      /* Raw mode is on and no other thread reads stdin yet */
      val (rows, cols) = terminal.terminalSize()
      termRows = rows
      termCols = cols
      if (fullScreen) {
        output(Ansi.ALT_SCREEN_ON + Ansi.CURSOR_HOME + Ansi.CSI + "2J")
        /* the input thread reads the reply */
        stopResize = Resize.onResize(() => if (shouldContinue) output(Ansi.SIZE_PROBE))
      }
      terminal.hideCursor()
      val (initialState, initialCmd) = app.init
      currentState = initialState
      processCommand(initialCmd)
    }

    /* Under the output lock, so the shutdown hook racing the main thread waits for it to finish
     * rather than let the JVM exit with the terminal half restored */
    private def cleanup(): Unit = outputLock.synchronized {
      if (cleanedUp.compareAndSet(false, true)) {
        stopResize()
        val sb = new StringBuilder(Ansi.SYNC_END + Ansi.MOUSE_OFF + Ansi.RESET)
        if (fullScreen) {
          sb ++= Ansi.ALT_SCREEN_OFF
          /* leaving the alternate screen takes the app with it: print the last frame back */
          if (!config.clearOnExit && last != null) sb ++= last.text + "\n"
        } else if (config.clearOnExit && inlineLines > 0)
          sb ++= Ansi.cursorUp(inlineLines) + Ansi.CSI + "J"
        terminal.write(sb.toString)
        terminal.showCursor()
        /* So cleanup doesn't depend on the outer `finally t.close()`. Closing twice is fine */
        terminal.exitRawMode()
        terminal.flush()
      }
    }

    /* Command executors */
    private def execFileRead(path: String): Either[String, String] =
      Try(Source.fromFile(path).mkString).toEither.left.map(e =>
        s"Read failed: ${e.getMessage}"
      )

    private def execFileWrite(
        path: String,
        content: String
    ): Either[String, Unit] =
      Try {
        val w = new java.io.PrintWriter(path);
        try w.write(content)
        finally w.close()
      }.toEither.left.map(e => s"Write failed: ${e.getMessage}")

    private def execFileLs(path: String): Either[String, List[String]] = {
      val f = new java.io.File(path)
      if (!f.exists()) Left(s"Path does not exist: $path")
      else if (!f.isDirectory()) Left(s"Not a directory: $path")
      else
        Option(f.listFiles())
          .toRight(s"Cannot read: $path")
          .map(_.map(_.getName()).sorted.toList)
    }

    private def execFileCwd(): Either[String, String] =
      Try(System.getProperty("user.dir")).toEither.left.map(e =>
        s"Failed: ${e.getMessage}"
      )

    private def execHttpGet(
        url: String,
        headers: Map[String, String]
    ): Either[String, String] = {
      import scala.sys.process._
      Try {
        val h = headers.flatMap { case (k, v) => Seq("-H", s"$k: $v") }
        (Seq("curl", "-s", "-f") ++ h ++ Seq(url)).!!
      }.toEither.left.map(e => s"HTTP GET failed: ${e.getMessage}")
    }

    private def execHttpPost(
        url: String,
        body: String,
        headers: Map[String, String]
    ): Either[String, String] = {
      import scala.sys.process._
      Try {
        val h = headers.flatMap { case (k, v) => Seq("-H", s"$k: $v") }
        (Seq("curl", "-s", "-f", "-X", "POST", "-d", body) ++ h ++ Seq(
          url
        )).!!
      }.toEither.left.map(e => s"HTTP POST failed: ${e.getMessage}")
    }

    private def execClipboardRead(): Either[String, String] = {
      import scala.sys.process._
      Try {
        val os = System.getProperty("os.name").toLowerCase
        if (os.contains("mac")) "pbpaste".!!
        else Seq("xclip", "-selection", "clipboard", "-o").!!
      }.toEither.left.map(e => s"Clipboard read failed: ${e.getMessage}")
    }

    private def execClipboardWrite(content: String): Either[String, Unit] = {
      import scala.sys.process._
      Try {
        val os = System.getProperty("os.name").toLowerCase
        val cmd = if (os.contains("mac")) Seq("pbcopy") else Seq("xclip", "-selection", "clipboard")
        val io = new ProcessIO(
          in => { in.write(content.getBytes); in.close() },
          _ => (),
          _ => ()
        )
        val proc = cmd.run(io)
        proc.exitValue(): Unit
      }.toEither.left.map(e => s"Clipboard write failed: ${e.getMessage}")
    }

    private def processCommand(cmd: Cmd[Message]): Unit = {
      implicit val ec: ExecutionContext = executionContext

      cmd match {
        case CmdNone        =>
        case CmdExit        => stop()
        case CmdHalt(code)  => cleanup(); System.exit(code)
        case CmdBatch(cmds) => cmds.foreach(processCommand)
        case CmdFileRead(p, f) =>
          Future(execFileRead(p)).foreach(r => updateState(f(r)))
        case CmdFileWrite(p, c, f) =>
          Future(execFileWrite(p, c)).foreach(r => updateState(f(r)))
        case CmdFileLs(p, f) =>
          Future(execFileLs(p)).foreach(r => updateState(f(r)))
        case CmdFileCwd(f) =>
          Future(execFileCwd()).foreach(r => updateState(f(r)))
        case CmdHttpGet(u, h, f) =>
          Future(execHttpGet(u, h)).foreach(r => updateState(f(r)))
        case CmdHttpPost(u, b, h, f) =>
          Future(execHttpPost(u, b, h)).foreach(r => updateState(f(r)))
        case CmdClipboardRead(f) =>
          Future(execClipboardRead()).foreach(r => updateState(f(r)))
        case CmdClipboardWrite(c, f) =>
          Future(execClipboardWrite(c)).foreach(r => updateState(f(r)))
        case CmdTask(t, f)   => Future(t()).foreach(r => updateState(f(r)))
        case CmdFire(effect) => Future(effect())
        case CmdAfterMs(delayMs, msg) =>
          Future { Thread.sleep(delayMs); updateState(msg) }
        case CmdShowCursor =>
          outputLock.synchronized { terminal.showCursor(); terminal.flush() }
        case CmdHideCursor =>
          outputLock.synchronized { terminal.hideCursor(); terminal.flush() }
        case CmdSetTitle(t) => output(Ansi.setTitle(t))
        case CmdFocus(name) => setFocus(name)
      }
    }

    /* Always redraw: an unchanged frame writes nothing, and a model mutated in place still shows */
    private def updateState(msg: Message): Unit = {
      stateLock.synchronized {
        val (newState, cmd) = app.update(msg, currentState)
        currentState = newState
        modelVersion += 1
        processCommand(cmd)
      }
      markDirty()
      tickWake.synchronized(tickWake.notifyAll())
    }

    private def readState(): State = stateLock.synchronized(currentState)

    private def flattenSubs(sub: Sub[Message]): List[Sub[Message]] =
      sub match {
        case SubNone        => Nil
        case SubBatch(subs) => subs.flatMap(flattenSubs)
        case other          => List(other)
      }

    private def getSubs: List[Sub[Message]] = flattenSubs(
      app.subscriptions(readState())
    )

    private def getKeyPressHandler(): Option[Key => Option[Message]] =
      getSubs.collectFirst { case OnKeyPress(h) => h }

    private val sentKittyIds = scala.collection.mutable.Set.empty[Int]

    /* ---- Rendering ---- */

    private def alignmentPad(width: Int, cols: Int): Int = config.alignment match {
      case Alignment.Left   => 0
      case Alignment.Center => math.max(0, (cols - width) / 2)
      case Alignment.Right  => math.max(0, cols - width)
    }

    /* Draws when something changed, at most maxFps times a second; changes in between share
     * the next frame. A frame that wrote nothing doesn't count */
    private def runRenderLoop(): Unit = {
      val frameNs = 1000000000L / math.max(1, config.maxFps)
      var due = Option.empty[Long]
      while (shouldContinue) {
        val frames = getSubs.collect { case OnFrame(f) => f }
        if (frames.isEmpty) {
          due = None
          wake.synchronized {
            while (!dirty && shouldContinue) wake.wait(1000)
            dirty = false
          }
          if (shouldContinue) {
            val started = System.nanoTime()
            if (draw()) sleepNs(frameNs - (System.nanoTime() - started))
          }
        } else {
          /* While animating this loop keeps the beat: each frame the app gets that frame's own
           * time, evenly spaced, unless one ran long, and the frame is drawn once it's applied */
          val now = System.nanoTime()
          val t = due.filter(_ + frameNs > now).getOrElse(now)
          sleepNs(t - now)
          frames.foreach(f => updateState(f(t / 1e9)))
          wake.synchronized { dirty = false }
          draw()
          due = Some(t + frameNs)
        }
      }
    }

    private def draw(): Boolean =
      try drawFrame()
      catch { case ex: Exception => handleRenderError(ex); false }

    private def sleepNs(ns: Long): Unit =
      if (ns > 0)
        try Thread.sleep(ns / 1000000L, (ns % 1000000L).toInt)
        catch { case _: InterruptedException => () }

    final private class Frame(
        val version: Long,
        val rows: Int,
        val cols: Int,
        val focus: Option[String],
        /* what goes on screen, the quit message included */
        val drawn: Drawn[Message],
        val indent: Int,
        val view: Drawn[Message]
    ) {
      def text: String = drawn.text
    }

    private def currentFrame(): Frame = {
      val (version, state, focused) = stateLock.synchronized((modelVersion, currentState, focus))
      val rows = termRows
      val cols = termCols
      val cached = latest
      if (
        cached != null && cached.version == version && cached.rows == rows &&
        cached.cols == cols && cached.focus == focused
      ) cached
      else {
        val drawn = app.view(state).draw(viewRoom(rows, cols).copy(focus = focused))
        drawn.focusOrder match {
          case order @ (first :: _) if !focused.exists(order.contains) =>
            setFocus(first)
            currentFrame()
          case _ =>
            val withQuit =
              if (config.showQuitMessage) Drawn[Message](drawn.text + "\n\n" + config.quitMessage)
              else drawn
            val indent = alignmentPad(withQuit.width, cols)
            val view = drawn.withHits(drawn.hits.map { case (r, h) => (r.moved(0, indent), h) })
            latest = new Frame(version, rows, cols, focused, withQuit, indent, view)
            latest
        }
      }
    }

    /* Full-screen apps get the terminal, less the quit message, as room for `fill`; inline ones
     * don't know which row they start on, so they get none */
    private def viewRoom(rows: Int, cols: Int): Room =
      if (!fullScreen) Room.Natural
      else {
        val quitLines = if (config.showQuitMessage) 2 + config.quitMessage.count(_ == '\n') else 0
        val height = Some(rows).filter(_ > 0).map(r => math.max(0, r - quitLines))
        Room(Some(cols).filter(_ > 0), height)
      }

    private def drawFrame(): Boolean =
      if (fullScreen) drawFullScreen(currentFrame()) else drawInline(currentFrame())

    /* Only the cells that changed, behind one cursor move per run, inside one synchronized
     * update, in one write */
    private def drawFullScreen(frame: Frame): Boolean = {
      val redraw = resized.getAndSet(false)
      /* the view paints itself into the grid: no text in between */
      val now = Screen.frame(frame.drawn, frame.indent, frame.rows, frame.cols, spare)
      onScreen = frame.view

      val out = new java.lang.StringBuilder(Ansi.SYNC_BEGIN)
      val wantMouse = frame.view.hits.nonEmpty
      if (wantMouse != mouseOn) out.append(if (wantMouse) Ansi.MOUSE_ON else Ansi.MOUSE_OFF)
      if (frame.drawn.uploads.nonEmpty)
        out.append(KittyProtocol.dedupeTransmits(frame.drawn.uploads, sentKittyIds))
      val before = if (redraw) {
        out.append(Ansi.RESET).append(Ansi.CURSOR_HOME).append(Ansi.CSI).append("2J")
        null
      } else shown
      Screen.diff(before, now, out)
      last = frame.drawn

      val wrote = out.length > Ansi.SYNC_BEGIN.length && outputLock.synchronized {
        if (!shouldContinue) false
        else {
          terminal.write(out.append(Ansi.SYNC_END).toString)
          terminal.flush()
          mouseOn = wantMouse
          true
        }
      }
      /* the grid not on screen is painted over next time */
      if (wrote) { spare = shown; shown = now }
      else spare = now
      wrote
    }

    /* Inline output rewrites its rows in place, and only when the text changed */
    private def drawInline(frame: Frame): Boolean =
      if (last != null && frame.text == last.text) false
      else {
        val lines = KittyProtocol.dedupeTransmits(frame.text, sentKittyIds).allLines
        val pad = " " * frame.indent
        val sb = new StringBuilder(Ansi.SYNC_BEGIN)
        if (inlineLines > 0) sb ++= Ansi.cursorUp(inlineLines)
        lines.foreach(line => sb ++= pad ++= line ++= Ansi.CLEAR_TO_EOL ++= "\n")
        /* clear rows the last frame had beyond this one, and come back up */
        val extra = inlineLines - lines.length
        if (extra > 0) sb ++= (Ansi.CLEAR_TO_EOL + "\n") * extra ++= s"${Ansi.CSI}${extra}A"
        sb ++= Ansi.SYNC_END
        outputLock.synchronized {
          if (!shouldContinue) false
          else {
            terminal.write(sb.toString)
            terminal.flush()
            inlineLines = lines.length
            last = frame.drawn
            true
          }
        }
      }

    /* ---- Subscriptions ---- */

    private val lastModifiedTimes = scala.collection.mutable.Map[String, Long]()
    private val lastPollTimes = scala.collection.mutable.Map[String, Long]()
    private val FileWatchMs = 100L

    /* Sleeps until a subscription is due or the model changes. Each interval keeps its own
     * steady clock, so re-subscribing doesn't reset it. With nothing subscribed, it never wakes */
    private def runTickLoop(): Unit = {
      val deadlines = scala.collection.mutable.Map[Long, Long]()
      var lastFileCheck = 0L
      while (shouldContinue)
        try {
          val seen = modelVersion
          val subs = getSubs
          val now = System.currentTimeMillis()

          /* the first tick is due at once; every subscription on a due interval fires */
          val ticks = subs.collect { case OnTimeEveryMs(ms, gen) => (math.max(1L, ms), gen) }
          val live = ticks.map(_._1).toSet
          deadlines.keys.filterNot(live).toList.foreach(deadlines.remove)
          val due = live.filter(ms => deadlines.getOrElseUpdate(ms, now) <= now)
          ticks.foreach { case (ms, gen) => if (due(ms)) updateState(gen()) }
          due.foreach { ms =>
            val next = deadlines(ms) + ms
            deadlines(ms) = if (next <= now) now + ms else next
          }

          val fileWatches = subs.collect { case OnFileWatch(p, f) => (p, f) }
          if (fileWatches.nonEmpty && now - lastFileCheck >= FileWatchMs) {
            lastFileCheck = now
            fileWatches.foreach { case (path, onChange) => checkFile(path, onChange) }
          }

          val polls = subs.collect { case OnHttpPollMs(u, ms, h, f) => (u, ms, h, f) }
          polls.foreach { case (url, intervalMs, headers, onResponse) =>
            if (now - lastPollTimes.getOrElse(url, 0L) >= intervalMs) {
              lastPollTimes(url) = now
              poll(url, headers, onResponse)
            }
          }

          val nextDue = (deadlines.values ++
            (if (fileWatches.nonEmpty) Some(lastFileCheck + FileWatchMs) else None) ++
            polls.map { case (u, ms, _, _) => lastPollTimes.getOrElse(u, 0L) + ms })
            .foldLeft(Long.MaxValue)(math.min)
          tickWake.synchronized {
            if (shouldContinue && modelVersion == seen) {
              if (nextDue == Long.MaxValue) tickWake.wait()
              else {
                val waitMs = nextDue - System.currentTimeMillis()
                if (waitMs > 0) tickWake.wait(waitMs)
              }
            }
          }
        } catch {
          case _: InterruptedException => ()
          case ex: Exception           => handleTickError(ex)
        }
    }

    private def checkFile(path: String, onChange: Either[String, String] => Message): Unit =
      try {
        val file = new java.io.File(path)
        if (file.exists()) {
          val currentModified = file.lastModified()
          val lastModified = lastModifiedTimes.getOrElse(path, 0L)
          if (currentModified > lastModified) {
            lastModifiedTimes(path) = currentModified
            /* 0: first seen, so nothing to compare against */
            if (lastModified > 0) {
              val content = Source.fromFile(path).mkString
              updateState(onChange(Right(content)))
            }
          }
        } else {
          lastModifiedTimes(path) = 0L
        }
      } catch {
        case ex: Exception =>
          updateState(onChange(Left(s"File watch error: ${ex.getMessage}")))
      }

    private def poll(
        url: String,
        headers: Map[String, String],
        onResponse: Either[String, String] => Message
    ): Unit =
      scala.concurrent.Future {
        import scala.sys.process._
        try {
          val headerArgs = headers.flatMap { case (k, v) => Seq("-H", s"$k: $v") }
          val response = (Seq("curl", "-s", "-f") ++ headerArgs ++ Seq(url)).!!
          updateState(onResponse(Right(response)))
        } catch {
          case ex: Exception =>
            updateState(onResponse(Left(s"HTTP poll failed: ${ex.getMessage}")))
        }
      }(executionContext)

    /* ---- Input ---- */

    private def runInputLoop(): Unit =
      while (shouldContinue)
        try {
          val input = terminal.readInput()
          if (input == -1) {
            /* stdin closed (EOF) — exit quietly rather than busy-looping. */
            stop()
          } else {
            KeyParser.parseInput(input, terminal) match {
              case InputEvent.Mouse(ev) =>
                if (ev.isWheel && ev.press)
                  currentFrame().view.scrollAt(ev.wheelDelta, ev.row, ev.col).foreach(updateState)
                else if (ev.isLeftPress) {
                  onScreen.focusAt(ev.row, ev.col).foreach(setFocus)
                  onScreen.clickAt(ev.row, ev.col).foreach(updateState)
                }
              case InputEvent.Size(rows, cols) =>
                termRows = rows
                termCols = cols
                resized.set(true)
                markDirty()
              case InputEvent.KeyIn(key) if config.quitKeys.contains(key) =>
                stop()
              case InputEvent.KeyIn(key) =>
                val frame = currentFrame()
                frame.view.focusOrder match {
                  case order @ (first :: _) if key == Key.Tab || key == Key.ShiftTab =>
                    val step = if (key == Key.Tab) 1 else -1
                    val at = frame.focus.map(order.indexOf).filter(_ >= 0)
                    setFocus(at.fold(first)(i => order(Math.floorMod(i + step, order.length))))
                  case _ =>
                    /* the view first (a viewport scrolling), then the subscription */
                    frame.view
                      .keyPress(key, frame.focus)
                      .orElse(getKeyPressHandler().flatMap(_(key)))
                      .foreach(updateState)
                }
            }
          }
        } catch {
          /* During teardown reads fail by design — stay silent. */
          case _: Exception if !shouldContinue => ()
          case ex: Exception =>
            handleInputError(ex)
            Thread.sleep(10)
        }

    private def handleRenderError(ex: Throwable): Unit = output(s"Render error: ${ex.getMessage}\n")

    private def handleTickError(ex: Throwable): Unit = {}

    private def handleInputError(ex: Throwable): Unit =
      Try(output(s"\nInput error: ${ex.getMessage}\n"))

  }

}

/** Visual preset for [[loader]]. Controls the bar glyphs and color for bounded loaders, and the
  * spinner frames + color for streaming loaders.
  */
final private case class LoaderStyle(
    fill: Char = '█',
    empty: Char = '░',
    open: String = "",
    close: String = "",
    head: String = "",
    smooth: Boolean = false,
    spinner: SpinnerStyle = SpinnerStyle.Dots,
    color: Color = Color.Cyan
)

private object LoaderStyle {
  /* Smooth gradient blocks `████▊░░░` (default). */
  val Blocks = LoaderStyle(smooth = true, spinner = SpinnerStyle.Grow)

  /* Classic bracketed bar `[██████░░░░]`. */
  val Bar = LoaderStyle(open = "[", close = "]", color = Color.Green)

  /* Retro ASCII with an arrow head `[====>    ]`. */
  val Ascii =
    LoaderStyle('=', ' ', "[", "]", ">", spinner = SpinnerStyle.Line, color = Color.Yellow)

  /* Dotted `●●●●∙∙∙∙`. */
  val Dots = LoaderStyle('●', '∙', spinner = SpinnerStyle.Bounce, color = Color.Magenta)

  /* Heavy/light rule `━━━━────`. */
  val Line = LoaderStyle('━', '─', spinner = SpinnerStyle.Line, color = Color.Blue)

  /* Segmented pipes `▰▰▰▱▱▱`. */
  val Pipes = LoaderStyle('▰', '▱', spinner = SpinnerStyle.Arrow, color = Color.BrightMagenta)

  /* All built-in styles, in display order. */
  val all: Seq[LoaderStyle] = Seq(Blocks, Bar, Ascii, Dots, Line, Pipes)
}

/** Wrap any collection or iterator and stream a live progress bar to the terminal as you iterate.
  * Spins up a tiny [[LayoutzApp]] on a background daemon thread; the caller only sees an
  * `Iterator`.
  *
  * {{{
  * for (n <- loader("Processing", 1 to 100)) Thread.sleep(20)
  * for (n <- loader("Rendering", 1 to 100).ascii) Thread.sleep(20)
  * for (line <- loader.stream("Reading", io.Source.fromFile("big.log").getLines())) handle(line)
  * }}}
  */
object loader {
  import java.util.concurrent.atomic.{AtomicInteger, AtomicBoolean}

  /* Wrap a sized collection ...renders an inline progress bar with N/total + %. */
  def apply[A](items: Iterable[A]): Loader[A] = apply("", items)
  def apply[A](label: String, items: Iterable[A]): Loader[A] =
    new Loader(
      label,
      LoaderStyle.Blocks,
      (l, s) => new BoundedIter(l, items.size, items.iterator, s)
    )

  /* Wrap an iterator whose size isn't known ..renders a spinner + running count. */
  def stream[A](items: Iterator[A]): Loader[A] = stream("", items)
  def stream[A](label: String, items: Iterator[A]): Loader[A] =
    new Loader(label, LoaderStyle.Blocks, (l, s) => new StreamingIter(l, items, s))

  /** A lazy, restyleable progress wrapper. Iterate it (usually via `for`) to start the display;
    * chain a style accessor first to change its look:
    *
    * {{{
    * for (f <- loader("Resizing", files).ascii) resize(f)
    * for (u <- loader("Crawling", urls).styled(fill = '#', color = Color.Green)) fetch(u)
    * }}}
    */
  final class Loader[A] private[loader] (
      label: String,
      style: LoaderStyle,
      mk: (String, LoaderStyle) => Iterator[A]
  ) extends Iterable[A] {
    def iterator: Iterator[A] = mk(label, style)

    private def withStyle(s: LoaderStyle): Loader[A] = new Loader(label, s, mk)

    /* Smooth gradient blocks `████▊░░░` (default). */
    def blocks: Loader[A] = withStyle(LoaderStyle.Blocks)

    /* Classic bracketed bar `[██████░░░░]`. */
    def bar: Loader[A] = withStyle(LoaderStyle.Bar)

    /* Retro ASCII with an arrow head `[====>    ]`. */
    def ascii: Loader[A] = withStyle(LoaderStyle.Ascii)

    /* Dotted `●●●●∙∙∙∙`. */
    def dots: Loader[A] = withStyle(LoaderStyle.Dots)

    /* Heavy/light rule `━━━━────`. */
    def line: Loader[A] = withStyle(LoaderStyle.Line)

    /* Segmented pipes `▰▰▰▱▱▱`. */
    def pipes: Loader[A] = withStyle(LoaderStyle.Pipes)

    /* Custom style; unspecified fields keep the current style's values. */
    def styled(
        fill: Char = style.fill,
        empty: Char = style.empty,
        open: String = style.open,
        close: String = style.close,
        head: String = style.head,
        smooth: Boolean = style.smooth,
        spinner: SpinnerStyle = style.spinner,
        color: Color = style.color
    ): Loader[A] =
      withStyle(LoaderStyle(fill, empty, open, close, head, smooth, spinner, color))
  }

  /* Fractional block glyphs for the smooth-fill boundary cell (1/8 .. 8/8). */
  private val BlockEighths = Array("", "▏", "▎", "▍", "▌", "▋", "▊", "▉")
  private def paint(c: Color, s: String): String = if (c == Color.NoColor) s else c(s).render
  private def dimStr(s: String): String = Text(s).style(Style.Dim).render

  private def renderBar(style: LoaderStyle, progress: Double, width: Int): String = {
    val p = math.max(0.0, math.min(1.0, progress))
    val exact = p * width
    val filled = exact.toInt
    if (style.smooth) {
      val eighths = ((exact - filled) * 8).toInt
      val hasPartial = filled < width && eighths > 0
      val partial = if (hasPartial) BlockEighths(eighths) else ""
      val used = filled + (if (hasPartial) 1 else 0)
      val body = paint(style.color, style.fill.toString * filled + partial)
      style.open + body + dimStr(style.empty.toString * (width - used)) + style.close
    } else {
      val showHead = style.head.nonEmpty && filled > 0 && filled < width
      val head = if (showHead) style.head else ""
      val emptyCount = math.max(0, width - filled - head.length)
      val body = paint(style.color, style.fill.toString * filled + head)
      style.open + body + dimStr(style.empty.toString * emptyCount) + style.close
    }
  }

  /* Shows the cursor again if the JVM dies before the app's own cleanup runs */
  java.lang.Runtime
    .getRuntime
    .addShutdownHook(new Thread(
      () => {
        System.out.print(Ansi.CSI + "?25h")
        System.out.flush()
      },
      "layoutz-loader-cleanup"
    ))

  sealed private trait LoaderMsg
  private case object LoaderTick extends LoaderMsg

  final private class BoundedLoaderApp(
      label: String,
      total: Int,
      style: LoaderStyle,
      doneRef: AtomicInteger,
      finishedRef: AtomicBoolean
  ) extends LayoutzApp[Unit, LoaderMsg] {
    def init: (Unit, Cmd[LoaderMsg]) = ((), Cmd.none)

    def update(msg: LoaderMsg, s: Unit): (Unit, Cmd[LoaderMsg]) =
      if (finishedRef.get()) ((), Cmd.exit) else ((), Cmd.none)

    def subscriptions(s: Unit): Sub[LoaderMsg] =
      Sub.time.everyMs(60, LoaderTick)

    def view(s: Unit): Element = Text(renderLine())

    def renderLine(): String = {
      val done = doneRef.get()
      val progress = if (total > 0) math.min(1.0, done.toDouble / total) else 1.0
      val bar = renderBar(style, progress, 20)
      val pct = (progress * 100).toInt
      val prefix = if (label.isEmpty) "" else s"$label "
      s"$prefix$bar $done/$total ($pct%)"
    }

    def finalLine(): String = renderLine()
  }

  final private class StreamingLoaderApp(
      label: String,
      style: LoaderStyle,
      doneRef: AtomicInteger,
      finishedRef: AtomicBoolean
  ) extends LayoutzApp[Int, LoaderMsg] {
    private val frames = style.spinner.frames
    private val frameRef = new AtomicInteger(0)

    def init: (Int, Cmd[LoaderMsg]) = (0, Cmd.none)

    def update(msg: LoaderMsg, frame: Int): (Int, Cmd[LoaderMsg]) = {
      val next = frame + 1
      frameRef.set(next)
      if (finishedRef.get()) (frame, Cmd.exit) else (next, Cmd.none)
    }

    def subscriptions(frame: Int): Sub[LoaderMsg] =
      Sub.time.everyMs(80, LoaderTick)

    def view(frame: Int): Element = Text(renderLine())

    def renderLine(): String = {
      val spin = paint(style.color, frames(java.lang.Math.floorMod(frameRef.get(), frames.length)))
      val prefix = if (label.isEmpty) "" else s"$label "
      s"$spin $prefix(${doneRef.get()} processed)"
    }

    def finalLine(): String = prefixLabel + s"${doneRef.get()} processed"
    private def prefixLabel: String = if (label.isEmpty) "" else s"$label "
  }

  private def spawn[S, M](app: LayoutzApp[S, M]): Thread = {
    val t = new Thread(
      () => {
        app.run(
          inline = true,
          maxFps = 16,
          showQuitMessage = false,
          clearOnExit = false
        )
        ()
      },
      "layoutz-loader"
    )
    t.setDaemon(true)
    t.start()
    t
  }

  abstract private class BaseLoaderIter[A](under: Iterator[A]) extends Iterator[A] {
    protected val doneRef = new AtomicInteger(0)
    protected val finishedRef = new AtomicBoolean(false)
    protected def appThread: Thread
    protected def renderFinalLine(): String
    private var closed = false

    private def shutdown(): Unit = if (!closed) {
      closed = true
      finishedRef.set(true)
      try appThread.join(500)
      catch { case _: InterruptedException => () }
      /* The render loop may have stopped before drawing the finished state */
      val out = System.out
      out.print(Ansi.cursorUp(1) + renderFinalLine() + Ansi.CLEAR_TO_EOL + "\n")
      out.flush()
    }

    def hasNext: Boolean = {
      val h = under.hasNext
      if (!h) shutdown()
      h
    }

    def next(): A = {
      val v = under.next()
      doneRef.incrementAndGet()
      v
    }
  }

  final private class BoundedIter[A](
      label: String,
      total: Int,
      under: Iterator[A],
      style: LoaderStyle
  ) extends BaseLoaderIter[A](under) {
    private val app = new BoundedLoaderApp(label, total, style, doneRef, finishedRef)
    protected val appThread: Thread = spawn(app)
    protected def renderFinalLine(): String = app.finalLine()
  }

  final private class StreamingIter[A](label: String, under: Iterator[A], style: LoaderStyle)
      extends BaseLoaderIter[A](under) {
    private val app = new StreamingLoaderApp(label, style, doneRef, finishedRef)
    protected val appThread: Thread = spawn(app)
    protected def renderFinalLine(): String = app.finalLine()
  }
}

/** One-shot interactive prompts. Each takes over the tty briefly, returns a value, and leaves a
  * single committed line behind..
  */
object Ask {

  private val CLEAR_BELOW = Ansi.CSI + "J"

  private def withTty[A](body: SttyTerminal => A): Option[A] =
    SttyTerminal.create().toOption.map { t =>
      t.enterRawMode()
      t.hideCursor()
      try body(t)
      finally {
        t.showCursor()
        t.exitRawMode()
        t.flush()
      }
    }

  private def repaint(t: SttyTerminal, frame: String, prevLines: Int): Int = {
    val lines = frame.allLines
    val sb = new StringBuilder
    if (prevLines > 0) sb.append(Ansi.cursorUp(prevLines))
    lines.foreach(l => sb.append(l).append(Ansi.CLEAR_TO_EOL).append("\n"))
    if (prevLines > lines.length) sb.append(CLEAR_BELOW)
    t.write(sb.toString); t.flush()
    lines.length
  }

  private def commit(t: SttyTerminal, summary: String, prevLines: Int): Unit = {
    val sb = new StringBuilder
    if (prevLines > 0) sb.append(Ansi.cursorUp(prevLines))
    sb.append(summary).append(Ansi.CLEAR_TO_EOL).append("\n")
    if (prevLines > 1) sb.append(CLEAR_BELOW)
    t.write(sb.toString); t.flush()
  }

  private def erase(t: SttyTerminal, prevLines: Int): Unit = if (prevLines > 0) {
    t.write(Ansi.cursorUp(prevLines) + CLEAR_BELOW)
    t.flush()
  }

  private def colored(c: Color, s: String): String = c(s).render
  private def dim(s: String): String = Text(s).style(Style.Dim).render

  private[layoutz] def renderInputFrame(
      prompt: String,
      value: String,
      placeholder: String
  ): String = {
    val body =
      if (value.isEmpty && placeholder.nonEmpty) dim(placeholder)
      else value
    prompt + body + colored(Color.Cyan, "▌")
  }

  private[layoutz] def renderConfirmFrame(
      question: String,
      yes: Boolean,
      affirmative: String,
      negative: String
  ): String = {
    def btn(text: String, active: Boolean, bg: Color): String = {
      val padded = s"  $text  "
      if (active) padded.color(Color.White).colorBg(bg).style(Style.Bold).render
      else padded
    }
    question + "\n  " +
      btn(affirmative, yes, Color.Green) + "  " +
      btn(negative, !yes, Color.Red)
  }

  private[layoutz] def renderChooseFrame[A](
      prompt: String,
      items: Seq[A],
      idx: Int,
      render: A => String
  ): String = {
    val rows = items.zipWithIndex.map { case (item, i) =>
      val label = render(item)
      if (i == idx) colored(Color.Cyan, "› " + label) else "  " + label
    }
    (if (prompt.nonEmpty) prompt + "\n" else "") + rows.mkString("\n")
  }

  /* Prompt for a single line of text. */
  def input(
      prompt: String = "› ",
      placeholder: String = "",
      initial: String = ""
  ): Option[String] = withTty { t =>
    @scala.annotation.tailrec
    def loop(value: String, prevLines: Int): Option[String] =
      KeyParser.parse(t.readInput(), t) match {
        case Key.Enter =>
          commit(t, prompt + value, prevLines); Some(value)
        case Key.Escape | Key.Ctrl('C') | Key.Ctrl('D') =>
          erase(t, prevLines); None
        case Key.Backspace if value.nonEmpty =>
          val nv = value.dropRight(1)
          loop(nv, repaint(t, renderInputFrame(prompt, nv, placeholder), prevLines))
        case Key.Char(c) =>
          val nv = value + c
          loop(nv, repaint(t, renderInputFrame(prompt, nv, placeholder), prevLines))
        case _ =>
          loop(value, prevLines)
      }
    val initLines = repaint(t, renderInputFrame(prompt, initial, placeholder), 0)
    loop(initial, initLines)
  }.flatten

  def confirm(
      question: String,
      default: Boolean = true,
      affirmative: String = "Yes",
      negative: String = "No"
  ): Boolean = withTty { t =>
    def picked(yes: Boolean, prevLines: Int): Boolean = {
      val label = if (yes) affirmative else negative
      commit(t, question + " " + colored(Color.Cyan, label), prevLines)
      yes
    }
    @scala.annotation.tailrec
    def loop(yes: Boolean, prevLines: Int): Boolean =
      KeyParser.parse(t.readInput(), t) match {
        case Key.Enter                     => picked(yes, prevLines)
        case Key.Char('y') | Key.Char('Y') => picked(true, prevLines)
        case Key.Char('n') | Key.Char('N') => picked(false, prevLines)
        case Key.Left | Key.Right | Key.Tab =>
          val ny = !yes
          loop(ny, repaint(t, renderConfirmFrame(question, ny, affirmative, negative), prevLines))
        case Key.Escape | Key.Ctrl('C') | Key.Ctrl('D') =>
          erase(t, prevLines); !default
        case _ => loop(yes, prevLines)
      }
    val initLines = repaint(t, renderConfirmFrame(question, default, affirmative, negative), 0)
    loop(default, initLines)
  }.getOrElse(default)

  def choose[A](prompt: String, items: Seq[A]): Option[A] =
    choose(prompt, items, (a: A) => a.toString)

  def choose[A](prompt: String, items: Seq[A], render: A => String): Option[A] =
    if (items.isEmpty) None
    else
      withTty { t =>
        @scala.annotation.tailrec
        def loop(idx: Int, prevLines: Int): Option[A] =
          KeyParser.parse(t.readInput(), t) match {
            case Key.Enter =>
              val pick = items(idx)
              commit(t, prompt + " " + colored(Color.Cyan, render(pick)), prevLines)
              Some(pick)
            case Key.Up =>
              val ni = (idx - 1 + items.length) % items.length
              loop(ni, repaint(t, renderChooseFrame(prompt, items, ni, render), prevLines))
            case Key.Down | Key.Tab =>
              val ni = (idx + 1) % items.length
              loop(ni, repaint(t, renderChooseFrame(prompt, items, ni, render), prevLines))
            case Key.Escape | Key.Ctrl('C') | Key.Ctrl('D') =>
              erase(t, prevLines); None
            case _ => loop(idx, prevLines)
          }
        val initLines = repaint(t, renderChooseFrame(prompt, items, 0, render), 0)
        loop(0, initLines)
      }.flatten

  def chooseMany(prompt: String, items: Seq[String], limit: Int = 0): Option[Seq[String]] =
    chooseMany[String](prompt, items, limit, (s: String) => s)

  def chooseMany[A](
      prompt: String,
      items: Seq[A],
      limit: Int,
      render: A => String
  ): Option[Seq[A]] =
    if (items.isEmpty) None
    else
      withTty { t =>
        @scala.annotation.tailrec
        def loop(idx: Int, selected: Set[Int], prevLines: Int): Option[Seq[A]] = {
          val n = repaint(
            t,
            renderChooseManyFrame(prompt, items, idx, selected, limit, render),
            prevLines
          )
          KeyParser.parse(t.readInput(), t) match {
            case Key.Enter =>
              val picks =
                items.zipWithIndex.collect { case (item, i) if selected.contains(i) => item }
              val summary =
                if (picks.isEmpty) prompt + " " + dim("(nothing)")
                else prompt + " " + colored(Color.Cyan, picks.map(render).mkString(", "))
              commit(t, summary, n); Some(picks)
            case Key.Up =>
              loop((idx - 1 + items.length) % items.length, selected, n)
            case Key.Down =>
              loop((idx + 1) % items.length, selected, n)
            case Key.Char(' ') | Key.Tab =>
              val toggled =
                if (selected.contains(idx)) selected - idx
                else if (limit > 0 && selected.size >= limit) selected
                else selected + idx
              loop(idx, toggled, n)
            case Key.Escape | Key.Ctrl('C') | Key.Ctrl('D') =>
              erase(t, n); None
            case _ => loop(idx, selected, n)
          }
        }
        loop(0, Set.empty, 0)
      }.flatten

  private[layoutz] def renderChooseManyFrame[A](
      prompt: String,
      items: Seq[A],
      idx: Int,
      selected: Set[Int],
      limit: Int,
      render: A => String
  ): String = {
    val rows = items.zipWithIndex.map { case (item, i) =>
      val mark = if (selected.contains(i)) colored(Color.Green, "[x]") else dim("[ ]")
      val label = render(item)
      val row = mark + " " + label
      if (i == idx) colored(Color.Cyan, "› ") + row else "  " + row
    }
    val header =
      if (prompt.isEmpty) ""
      else {
        val tag =
          if (limit > 0) s" (${selected.size}/$limit)"
          else if (selected.nonEmpty) s" (${selected.size})"
          else ""
        prompt + dim(tag) + "\n"
      }
    header + rows.mkString("\n")
  }

  def spin[A](label: String, style: SpinnerStyle = SpinnerStyle.Dots)(task: => A): A = {
    import java.util.concurrent.atomic.AtomicBoolean
    val done = new AtomicBoolean(false)
    val out = System.out
    val frames = style.frames
    out.print(Ansi.CSI + "?25l"); out.flush()
    val ticker = new Thread(
      () => {
        var i = 0
        while (!done.get()) {
          val frame = colored(Color.Cyan, frames(i % frames.length)) + " " + label
          out.print("\r" + frame + Ansi.CLEAR_TO_EOL); out.flush()
          i += 1
          try Thread.sleep(80)
          catch { case _: InterruptedException => () }
        }
      },
      "ask-spin"
    )
    ticker.setDaemon(true)
    ticker.start()

    val (result, ok, err) =
      try {
        val r = task
        (r, true, null: Throwable)
      } catch { case t: Throwable => (null.asInstanceOf[A], false, t) }

    done.set(true)
    try ticker.join(500)
    catch { case _: InterruptedException => () }
    val glyph = if (ok) "✓" else "✗"
    val finished = colored(if (ok) Color.Green else Color.Red, glyph + " " + label)
    out.print("\r" + finished + Ansi.CLEAR_TO_EOL + "\n")
    out.print(Ansi.CSI + "?25h"); out.flush()
    if (err != null) throw err else result
  }

  def write(
      prompt: String = "",
      placeholder: String = "Write something…",
      initial: String = "",
      hint: String = "(Enter for newline, Ctrl+D to submit, Esc to cancel)"
  ): Option[String] = withTty { t =>
    @scala.annotation.tailrec
    def loop(value: String, prevLines: Int): Option[String] = {
      val n = repaint(t, renderWriteFrame(prompt, value, placeholder, hint), prevLines)
      KeyParser.parse(t.readInput(), t) match {
        case Key.Ctrl('D') =>
          val firstLine = value.linesIterator.toSeq.headOption.getOrElse("")
          val summary = if (value.contains('\n')) firstLine + " …" else firstLine
          commit(t, (if (prompt.nonEmpty) prompt + " " else "") + colored(Color.Cyan, summary), n)
          Some(value)
        case Key.Escape | Key.Ctrl('C') =>
          erase(t, n); None
        case Key.Enter                       => loop(value + "\n", n)
        case Key.Char(c)                     => loop(value + c, n)
        case Key.Backspace if value.nonEmpty => loop(value.dropRight(1), n)
        case _                               => loop(value, n)
      }
    }
    loop(initial, 0)
  }.flatten

  private[layoutz] def renderWriteFrame(
      prompt: String,
      value: String,
      placeholder: String,
      hint: String
  ): String = {
    val header = if (prompt.nonEmpty) prompt + "\n" else ""
    val body =
      if (value.isEmpty && placeholder.nonEmpty) dim(placeholder) + colored(Color.Cyan, "▌")
      else value + colored(Color.Cyan, "▌")
    val footer = if (hint.nonEmpty) "\n" + dim(hint) else ""
    header + body + footer
  }

  def filter(prompt: String, items: Seq[String]): Option[String] =
    filter(prompt, items, 10, (s: String) => s)

  def filter[A](
      prompt: String,
      items: Seq[A],
      height: Int,
      render: A => String
  ): Option[A] =
    if (items.isEmpty) None
    else
      withTty { t =>
        @scala.annotation.tailrec
        def loop(query: String, idx: Int, prevLines: Int): Option[A] = {
          val matches = fuzzyMatches(query, items, render)
          val safeIdx =
            if (matches.isEmpty) 0
            else math.max(0, math.min(idx, matches.length - 1))
          val n = repaint(
            t,
            renderFilterFrame(prompt, query, matches, safeIdx, height, render),
            prevLines
          )
          KeyParser.parse(t.readInput(), t) match {
            case Key.Enter if matches.nonEmpty =>
              val pick = matches(safeIdx)
              commit(t, prompt + query + "  " + colored(Color.Cyan, render(pick)), n)
              Some(pick)
            case Key.Up if matches.nonEmpty =>
              loop(query, (safeIdx - 1 + matches.length) % matches.length, n)
            case Key.Down | Key.Tab if matches.nonEmpty =>
              loop(query, (safeIdx + 1) % matches.length, n)
            case Key.Backspace if query.nonEmpty =>
              loop(query.dropRight(1), 0, n)
            case Key.Char(c) =>
              loop(query + c, 0, n)
            case Key.Escape | Key.Ctrl('C') | Key.Ctrl('D') =>
              erase(t, n); None
            case _ => loop(query, safeIdx, n)
          }
        }
        loop("", 0, 0)
      }.flatten

  private[layoutz] def fuzzyScore(query: String, target: String): Option[Int] = {
    if (query.isEmpty) return Some(0)
    val q = query.toLowerCase
    val s = target.toLowerCase
    var qi, ti, lastMatch, gap = 0
    lastMatch = -1
    while (qi < q.length && ti < s.length) {
      if (q.charAt(qi) == s.charAt(ti)) {
        if (lastMatch >= 0) gap += ti - lastMatch - 1
        lastMatch = ti
        qi += 1
      }
      ti += 1
    }
    if (qi == q.length) Some(gap) else None
  }

  private[layoutz] def fuzzyMatches[A](query: String, items: Seq[A], render: A => String): Seq[A] =
    if (query.isEmpty) items
    else
      items.iterator
        .flatMap(item => fuzzyScore(query, render(item)).map(score => (item, score)))
        .toSeq
        .sortBy(_._2)
        .map(_._1)

  private[layoutz] def renderFilterFrame[A](
      prompt: String,
      query: String,
      matches: Seq[A],
      idx: Int,
      height: Int,
      render: A => String
  ): String = {
    val total = matches.length
    val h = math.max(0, math.min(height, total))
    val top =
      if (total <= h) 0
      else math.max(0, math.min(idx - h / 2, total - h))
    val visible = matches.slice(top, top + h)
    val rows = visible.zipWithIndex.map { case (item, i) =>
      val absoluteIdx = top + i
      val label = render(item)
      if (absoluteIdx == idx) colored(Color.Cyan, "› " + label) else "  " + label
    }
    val header = prompt + query + colored(Color.Cyan, "▌")
    val list = if (rows.isEmpty) dim("  (no matches)") else rows.mkString("\n")
    header + "\n" + list
  }

  final private[layoutz] case class FileEntry(name: String, isDir: Boolean) {
    def display: String = if (isDir) name + "/" else name
  }

  private def listEntries(path: String): Either[String, Seq[FileEntry]] = {
    val f = new java.io.File(path)
    if (!f.exists()) Left(s"not found: $path")
    else if (!f.isDirectory) Left(s"not a directory: $path")
    else
      Option(f.listFiles())
        .toRight(s"cannot read: $path")
        .map { arr =>
          val sorted = arr.toSeq
            .map(c => FileEntry(c.getName, c.isDirectory))
            .sortBy(e => (!e.isDir, e.name.toLowerCase))
          FileEntry("..", isDir = true) +: sorted
        }
  }

  def file(start: String = ".", height: Int = 12): Option[String] = withTty { t =>
    @scala.annotation.tailrec
    def loop(dir: String, idx: Int, prevLines: Int): Option[String] = {
      val canonical = new java.io.File(dir).getCanonicalPath
      listEntries(canonical) match {
        case Left(err) =>
          commit(t, dim(err), prevLines); None
        case Right(entries) =>
          val safeIdx = math.max(0, math.min(idx, entries.length - 1))
          val n = repaint(t, renderFileFrame(canonical, entries, safeIdx, height), prevLines)
          KeyParser.parse(t.readInput(), t) match {
            case Key.Enter =>
              val target = entries(safeIdx)
              val full = new java.io.File(canonical, target.name).getCanonicalPath
              if (target.isDir) loop(full, 0, n)
              else { commit(t, colored(Color.Cyan, full), n); Some(full) }
            case Key.Right =>
              val target = entries(safeIdx)
              if (target.isDir)
                loop(new java.io.File(canonical, target.name).getCanonicalPath, 0, n)
              else loop(canonical, safeIdx, n)
            case Key.Up =>
              loop(canonical, (safeIdx - 1 + entries.length) % entries.length, n)
            case Key.Down | Key.Tab =>
              loop(canonical, (safeIdx + 1) % entries.length, n)
            case Key.Left | Key.Backspace =>
              val parent = new java.io.File(canonical).getParent
              if (parent != null) loop(parent, 0, n) else loop(canonical, safeIdx, n)
            case Key.Escape | Key.Ctrl('C') | Key.Ctrl('D') =>
              erase(t, n); None
            case _ => loop(canonical, safeIdx, n)
          }
      }
    }
    loop(start, 0, 0)
  }.flatten

  private[layoutz] def renderFileFrame(
      path: String,
      entries: Seq[FileEntry],
      idx: Int,
      height: Int
  ): String = {
    val total = entries.length
    val h = math.max(0, math.min(height, total))
    val top =
      if (total <= h) 0
      else math.max(0, math.min(idx - h / 2, total - h))
    val visible = entries.slice(top, top + h)
    val rows = visible.zipWithIndex.map { case (e, i) =>
      val absoluteIdx = top + i
      val name = if (e.isDir) colored(Color.Blue, e.display) else e.display
      if (absoluteIdx == idx) colored(Color.Cyan, "› ") + name else "  " + name
    }
    val header = dim(path)
    header + "\n" + rows.mkString("\n")
  }

  def pager(content: String, height: Int = 0, lineNumbers: Boolean = true): Unit = {
    val lines = if (content.isEmpty) Array("") else content.splitLines
    withTty { t =>
      val termH = terminalHeight()
      val termW = t.terminalWidth()
      val h = if (height > 0) height else math.max(5, termH - 3)
      @scala.annotation.tailrec
      def loop(top: Int, prevLines: Int): Unit = {
        val maxTop = math.max(0, lines.length - h)
        val safeTop = math.max(0, math.min(top, maxTop))
        val n = repaint(t, renderPagerFrame(lines, safeTop, h, termW, lineNumbers), prevLines)
        KeyParser.parse(t.readInput(), t) match {
          case Key.Char('q') | Key.Escape | Key.Ctrl('C') => erase(t, n)
          case Key.Up                                     => loop(safeTop - 1, n)
          case Key.Down | Key.Enter                       => loop(safeTop + 1, n)
          case Key.PageUp                                 => loop(safeTop - h, n)
          case Key.PageDown | Key.Char(' ')               => loop(safeTop + h, n)
          case Key.Home                                   => loop(0, n)
          case Key.End                                    => loop(maxTop, n)
          case _                                          => loop(safeTop, n)
        }
      }
      loop(0, 0)
    }
    ()
  }

  private[layoutz] def renderPagerFrame(
      lines: Array[String],
      top: Int,
      h: Int,
      width: Int,
      lineNumbers: Boolean
  ): String = {
    val total = lines.length
    val visible = lines.slice(top, top + h)
    val numWidth = total.toString.length
    val gutter = if (lineNumbers) numWidth + 3 else 0
    val maxLineW = math.max(20, width - gutter)
    val body = visible.zipWithIndex.map { case (line, i) =>
      val truncated = if (line.length > maxLineW) line.take(maxLineW - 1) + "…" else line
      if (lineNumbers) {
        val prefix = dim(("%" + numWidth + "d │ ").format(top + i + 1))
        prefix + truncated
      } else truncated
    }.mkString("\n")
    val viewEnd = math.min(top + h, total)
    val percent = if (total == 0) 100 else (viewEnd * 100) / total
    val status =
      dim(s"  L${top + 1}–$viewEnd of $total  $percent%   ↑↓ PgUp/PgDn Home/End  q to quit")
    body + "\n" + status
  }

  private def terminalHeight(): Int = {
    import scala.sys.process._
    try {
      val out = Seq("sh", "-c", "stty size < /dev/tty").!!.trim
      out.split("\\s+") match {
        case Array(rows, _) => scala.util.Try(rows.toInt).getOrElse(24)
        case _              => 24
      }
    } catch { case _: Exception => 24 }
  }
}
