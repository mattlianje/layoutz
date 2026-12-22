import layoutz._

/* Mouse and resize demo: a sidebar of fixed width and a scrolling list that fill the terminal,
 * whatever its size. Click the buttons and the rows; scroll with the wheel or the arrow keys. */
object ClickApp extends LayoutzApp[ClickApp.Model, ClickApp.Msg] {

  final case class Model(count: Int, selected: Int, list: Viewport)

  sealed trait Msg
  case object Inc extends Msg
  case object Dec extends Msg
  final case class Pick(i: Int) extends Msg
  final case class ListMoved(to: Viewport) extends Msg

  val items: Seq[String] = (1 to 100).map(i => s"item $i")

  def init = (Model(0, 0, Viewport.Top), Cmd.none)

  def update(msg: Msg, m: Model) = msg match {
    case Inc           => (m.copy(count = m.count + 1), Cmd.none)
    case Dec           => (m.copy(count = m.count - 1), Cmd.none)
    case Pick(i)       => (m.copy(selected = i), Cmd.none)
    case ListMoved(to) => (m.copy(list = to), Cmd.none)
  }

  def subscriptions(m: Model) = Sub.onKeyPress {
    case Key.Char('+') => Some(Inc)
    case Key.Char('-') => Some(Dec)
    case _             => None
  }

  def view(m: Model): View[Msg] = {
    val rows = items.zipWithIndex.map { case (item, i) =>
      val line =
        if (i == m.selected) Text(s"› $item").color(Color.Cyan)
        else Text(s"  $item")
      line.onClick(Pick(i))
    }

    val sidebar = box("Counter")(
      row(button("-", Dec), s" ${m.count} ", button("+", Inc)),
      br,
      s"selected: ${items(m.selected)}",
      br,
      ul("+ / - or the buttons", "click a row to pick it", "wheel, ↑ ↓, PgUp PgDn")
        .color(Color.BrightBlack)
    )

    row(
      sidebar.fixedWidth(30).fill,
      box(s"Pick one of ${items.length}")(viewport(m.list, ListMoved(_))(rows: _*).fill).fill
    ).fill
  }
}

object ClickAppRunner {
  def main(args: Array[String]): Unit = ClickApp.run
}
