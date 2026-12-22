import layoutz._

/* Tab between the panes. Pick words with the arrows and Enter, or a click and Enter; the log on the
 * right follows the end as it grows. */
object PickerApp extends LayoutzApp[PickerApp.Model, PickerApp.Msg] {

  final case class Model(words: SelectList[String], picked: Vector[String], log: Viewport)

  sealed trait Msg
  final case class Moved(to: SelectList[String]) extends Msg
  final case class Picked(word: String) extends Msg
  final case class Scrolled(to: Viewport) extends Msg

  val nato: Seq[String] =
    ("alfa bravo charlie delta echo foxtrot golf hotel india juliett kilo lima mike november " +
      "oscar papa quebec romeo sierra tango uniform victor whiskey xray yankee zulu").split(' ').toSeq

  def init = (Model(SelectList(nato), Vector.empty, Viewport.Bottom), Cmd.none)

  def update(msg: Msg, m: Model) = msg match {
    case Moved(to)    => m.copy(words = to)
    case Picked(word) => m.copy(picked = m.picked :+ word)
    case Scrolled(to) => m.copy(log = to)
  }

  def subscriptions(m: Model) = Sub.none

  def pane(name: String, width: Int, body: View[Msg]): View[Msg] =
    box(name)(body.fill)
      .fixedWidth(width)
      .fill
      .focusable(name)
      .focusStyle(_.color(Color.Cyan).border(Border.Double))

  def pick(words: SelectList[String])(w: String): View[Msg] =
    if (words.selected.contains(w)) Text(w).style(Style.Reverse) else Text(w)

  def view(m: Model): View[Msg] =
    row(
      pane("nato", 16, selectList(m.words, Moved(_), Picked(_))(pick(m.words))),
      pane("picked", 20, viewport(m.log, Scrolled(_))(m.picked.map(Text(_)): _*))
    ).fixedHeight(9)

  def main(args: Array[String]): Unit = PickerApp.run
}
