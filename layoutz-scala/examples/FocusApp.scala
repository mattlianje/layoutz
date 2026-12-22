import layoutz._

/* Three counters: Tab, Shift-Tab or a click picks one, Up and Down change it, Enter moves on to
 * the next, r resets them all. */
object FocusApp extends LayoutzApp[FocusApp.Model, FocusApp.Msg] {

  final case class Model(counts: Vector[Int], focus: String)

  sealed trait Msg
  final case class Add(i: Int, by: Int) extends Msg
  final case class Next(i: Int) extends Msg
  final case class Focused(name: String) extends Msg
  case object Reset extends Msg

  val names: Vector[String] = Vector("a", "b", "c")

  def init = (Model(Vector(0, 0, 0), "a"), Cmd.none)

  def update(msg: Msg, m: Model) = msg match {
    case Add(i, by)    => (m.copy(counts = m.counts.updated(i, m.counts(i) + by)), Cmd.none)
    case Next(i)       => (m, Cmd.focus(names((i + 1) % names.length)))
    case Focused(name) => (m.copy(focus = name), Cmd.none)
    case Reset         => (m.copy(counts = m.counts.map(_ => 0)), Cmd.none)
  }

  def subscriptions(m: Model) = Sub.onFocus(Focused(_))

  def pane(i: Int, n: Int): View[Msg] =
    box(names(i))(n.toString)
      .fixedWidth(10)
      .focusable(names(i))
      .focusStyle(_.color(Color.Cyan).border(Border.Double))
      .onKey {
        case Key.Up    => Add(i, 1)
        case Key.Down  => Add(i, -1)
        case Key.Enter => Next(i)
      }

  def view(m: Model): View[Msg] =
    layout(
      row(m.counts.zipWithIndex.map { case (n, i) => pane(i, n) }: _*),
      Text(s"focus: ${m.focus}").style(Style.Dim)
    ).onKey { case Key.Char('r') => Reset }

  def main(args: Array[String]): Unit = FocusApp.run
}
