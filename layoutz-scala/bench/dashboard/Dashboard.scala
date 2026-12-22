package layoutz.bench

import layoutz._

object Dashboard {

  def view(k: Int): Element = row(
    box("Table")(
      table(
        Seq("id", "name", "value"),
        (1 to 40).map(i => Seq[Element](s"$i", s"item${i + k}", s"${i * k}"))
      )
    ),
    vstack(
      box("Bars")((1 to 15).map(i => inlineBar(s"b$i", ((i * k) % 100) / 100.0)): _*)
        .color(Color.Green),
      box("Log")((1 to 20).map(j =>
        Text(s"line ${j + k} lorem ipsum dolor sit amet").color(Color.Cyan)
      ): _*)
    )
  )

  case object Next

  final class App(busy: Boolean) extends LayoutzApp[Int, Next.type] {
    def init = (1, Cmd.none)
    def update(msg: Next.type, k: Int) = (k + 1, Cmd.none)
    def subscriptions(k: Int) = Sub.batch(
      Sub.onKeyPress { case Key.Char('+') => Some(Next); case _ => None },
      if (busy) Sub.time.everyMs(10, Next) else Sub.none
    )
    def view(k: Int) = Dashboard.view(k)
  }

  /* Times what the runtime does per frame before diffing: draw the view and paint the grid, the
   * same work JLine and ratatui are timed on. 2000 warmup frames for the JIT, then 2000 timed */
  def renderTime(): Double = {
    var grid: Screen.Canvas = null
    def frame(k: Int) = {
      grid = Screen.frame(view(k).draw(Room(200, 60)), 0, 60, 200, grid)
      grid.height
    }
    var sink = 0
    (1 to 2000).foreach(k => sink += frame(k))
    val frames = 2000
    val start = System.nanoTime()
    (1 to frames).foreach(k => sink += frame(k))
    val ms = (System.nanoTime() - start) / 1e6 / frames
    if (sink == 42) println()
    ms
  }

  def platform: String =
    if (System.getProperty("java.vm.name", "").contains("Native")) "Native"
    else s"JVM ${System.getProperty("java.specification.version")}"

  def main(args: Array[String]): Unit = args.headOption match {
    case Some("render")  => println(f"${renderTime()}%.4f")
    case Some("version") => println(platform)
    case Some("idle")    => new App(busy = false).run
    case Some("busy")    => new App(busy = true).run
    case _ =>
      System.err.println("usage: dashboard render|idle|busy|version")
      sys.exit(2)
  }
}
