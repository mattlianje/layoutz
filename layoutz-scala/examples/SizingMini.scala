import layoutz._

/* A nav of fixed width and a plot that fill the terminal: resize it and the plot redraws to fit */
object SizingMini extends LayoutzApp[Unit, Unit] {

  def init = ((), Cmd.none)
  def update(msg: Unit, m: Unit) = ((), Cmd.none)
  def subscriptions(m: Unit) = Sub.none

  def wave(w: Int, h: Int): Element = {
    val points = (0 to (w / 3.0 / 0.05 + 0.5).toInt).map(i => (i * 0.05, math.sin(i * 0.05)))
    plot(w - 6, h - 4, showOrigin = false)(Series(points, "sin").color(Color.Cyan))
  }

  def view(m: Unit): View[Unit] =
    row(
      box("nav")("home", "logs", "plots").fixedWidth(12).fill,
      box("wave")(sized(wave).fill).fill
    ).fill

  def main(args: Array[String]): Unit = SizingMini.run
}
