import layoutz._

/* Click - and + to count, or use the wheel; a click anywhere else in the box resets it */
object MouseMini extends LayoutzApp[Int, MouseMini.Msg] {

  sealed trait Msg
  case object Inc extends Msg
  case object Dec extends Msg
  case object Reset extends Msg

  def init = (0, Cmd.none)

  def update(msg: Msg, n: Int) = msg match {
    case Inc   => n + 1
    case Dec   => n - 1
    case Reset => 0
  }

  def subscriptions(n: Int) = Sub.none

  def view(n: Int): View[Msg] =
    box("counter")(row(button("-", Dec), n.toString, button("+", Inc)))
      .onScroll(d => if (d > 0) Dec else Inc)
      .onClick(Reset)

  def main(args: Array[String]): Unit = MouseMini.run
}
