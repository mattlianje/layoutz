package layoutz

import scala.util.Try
import sun.misc.{Signal, SignalHandler}

/* The JVM has no public way to hear SIGWINCH. sun.misc.Signal is unofficial, but every JDK still
 * ships it */
private[layoutz] object Resize {
  /* A no-op where there is no SIGWINCH, as on Windows */
  def onResize(action: () => Unit): () => Unit =
    Try {
      val winch = new Signal("WINCH")
      val defaults = Set(SignalHandler.SIG_DFL, SignalHandler.SIG_IGN)
      var previous: SignalHandler = null
      previous = Signal.handle(
        winch,
        signal => {
          Try(action())
          /* Whoever was listening before us (a line editor, say) still hears about it */
          Option(previous).filterNot(defaults).foreach(_.handle(signal))
        }
      )
      () => { Signal.handle(winch, previous); () }
    }.getOrElse(() => ())

  def raise(): Unit = Signal.raise(new Signal("WINCH"))
}
