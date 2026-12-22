package layoutz

import scala.scalanative.libc.{errno, stdlib}
import scala.scalanative.meta.LinktimeInfo
import scala.scalanative.posix.errno.EINTR
import scala.scalanative.posix.{signal, unistd}
import scala.scalanative.unsafe._
import scala.scalanative.unsigned._
import scala.util.Try

/* The self-pipe trick: a signal handler may not allocate or take locks, so ours only writes a
 * byte to a pipe, and a thread reading the other end runs the action. */
private[layoutz] object Resize {

  /* Not POSIX, so not in posixlib; 28 on Linux, macOS and the BSDs */
  final private val SIGWINCH = 28

  private def supported: Boolean =
    LinktimeInfo.isLinux || LinktimeInfo.isMac || LinktimeInfo.isFreeBSD ||
      LinktimeInfo.isOpenBSD || LinktimeInfo.isNetBSD

  /* For the handler: the pipe to write to (-1 when stopped), and a byte to write from */
  @volatile private var wakeFd: CInt = -1
  private val wakeByte: Ptr[Byte] = stdlib.malloc(1.toUSize).asInstanceOf[Ptr[Byte]]

  private val handler: CFuncPtr1[CInt, Unit] = CFuncPtr1.fromScalaFunction { (_: CInt) =>
    val fd = wakeFd
    if (fd >= 0) {
      /* write(2) may set errno under the code the signal interrupted */
      val saved = errno.errno
      unistd.write(fd, wakeByte, 1.toUSize)
      errno.errno = saved
    }
  }

  /* One listener at a time; a no-op where there is no SIGWINCH, as on Windows */
  def onResize(action: () => Unit): () => Unit = {
    val fds = stackalloc[CInt](2)
    if (!supported || unistd.pipe(fds) != 0) () => ()
    else {
      val readFd = fds(0)
      val writeFd = fds(1)
      wakeFd = writeFd
      val previous = signal.signal(SIGWINCH, handler)
      val watcher =
        new Thread(new Runnable { def run(): Unit = watch(readFd, action) }, "layoutz-resize")
      watcher.setDaemon(true)
      watcher.start()
      () => {
        signal.signal(SIGWINCH, previous)
        wakeFd = -1
        unistd.close(writeFd) /* the watcher reads end-of-file and stops */
        ()
      }
    }
  }

  /* One read drains a burst of signals, so a burst runs the action once */
  private def watch(readFd: CInt, action: () => Unit): Unit = {
    val buf = stackalloc[Byte](64)
    var n = unistd.read(readFd, buf, 64.toUSize)
    while (n > 0 || (n < 0 && errno.errno == EINTR)) {
      if (n > 0) Try(action())
      n = unistd.read(readFd, buf, 64.toUSize)
    }
    unistd.close(readFd)
  }

  def raise(): Unit = if (supported) signal.raise(SIGWINCH)
}
