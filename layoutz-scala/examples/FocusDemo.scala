import layoutz._

/* Pick a fighter, then Tab or Enter over to their fight log. The chart and the log fill whatever
 * room the terminal gives them, and follow it as it resizes. Esc quits. */
object FocusDemo extends LayoutzApp[FocusDemo.Model, FocusDemo.Msg] {

  final case class Model(fighters: SelectList[String], log: Viewport, focused: String)

  sealed trait Msg
  final case class Moved(to: SelectList[String]) extends Msg
  final case class Picked(name: String) extends Msg
  final case class Scrolled(to: Viewport) extends Msg
  final case class Focused(name: String) extends Msg

  /* Strikes a minute at the opening bell, how that changes each minute, and the share that land */
  final case class Pace(start: Double, fade: Double, accuracy: Double)

  val roster: Seq[(String, Pace)] = Seq(
    "Gegard Mousasi" -> Pace(48, -0.6, 0.50),
    "Rory MacDonald" -> Pace(62, -0.9, 0.42),
    "Jet Li"         -> Pace(70, -2.2, 0.55),
    "Lyoto Machida"  -> Pace(34, 0.2, 0.60),
    "Anderson Silva" -> Pace(38, 1.3, 0.50)
  )

  val names: Seq[String] = roster.map(_._1)

  val moves: Seq[String] = Seq(
    "jab lands",
    "low kick, checked",
    "double leg, stuffed",
    "right hand lands clean",
    "clinch, knee to the body",
    "circles out",
    "head kick, blocked",
    "slips the cross, counters",
    "takes the back",
    "sprawls, back to the feet"
  )

  /* Three five-minute rounds, an exchange every 11 seconds */
  def fightLog(name: String): Seq[String] = {
    val surname = name.split(' ').last
    (0 until 80).map { i =>
      val secs = i * 11
      val clock = f"${secs % 300 / 60}:${secs % 60}%02d"
      s"R${1 + secs / 300}  $clock  $surname  ${moves((i * 7 + name.length) % moves.length)}"
    }
  }

  def init = (Model(SelectList(names), Viewport.Bottom, ""), Cmd.none)

  def update(msg: Msg, m: Model) = msg match {
    case Moved(to)     => (m.copy(fighters = to, log = Viewport.Bottom), Cmd.none)
    case Picked(_)     => (m, Cmd.focus("log"))
    case Scrolled(to)  => (m.copy(log = to), Cmd.none)
    case Focused(name) => (m.copy(focused = name), Cmd.none)
  }

  def subscriptions(m: Model) = Sub.onFocus(Focused(_))

  def highlight[M](v: View[M]): View[M] = v.color(Color.Cyan).border(Border.Double)

  def view(m: Model): View[Msg] = {
    val name = m.fighters.selected.getOrElse("")
    val longest = names.map(_.length).max
    /* padded so the selected one shows as an even bar */
    def item(s: String): View[Msg] = {
      val t = Text(s" $s" + " " * (longest - s.length + 1))
      if (s == name) t.style(Style.Reverse) else t
    }
    val pace = roster.toMap.get(name).fold[View[Msg]](Text(""))(p =>
      sized((w, h) => paceChart(p, w, h)).fill
    )

    vstack(
      Text("layoutz · focus demo").style(Style.Bold),
      row(
        box("fighters")(selectList(m.fighters, Moved(_), Picked(_))(item).fill)
          .fixedWidth(22).fill.focusable("fighters").focusStyle(highlight),
        vstack(
          box("strikes/min · 3 rounds")(pace).fixedHeight(13).fill,
          box(s"fight log · $name")(
            viewport(m.log, Scrolled(_))(fightLog(name).map(Text(_)): _*).fill
          )
            .fill.focusable("log").focusStyle(highlight)
        ).fill
      ).fill,
      Text(s"focus: ${m.focused}   Tab switch · ↑↓ PgUp/PgDn · Enter → log · Esc quit").style(
        Style.Dim
      )
    ).fill
  }

  /* Strikes thrown and landed over fifteen minutes, drawn to whatever size it's given */
  def paceChart(p: Pace, w: Int, h: Int): Element = {
    val pw = math.max(4, w - 6) /* the y labels ("52.3 │") take 6 columns */
    val n = 6 * pw /* a few samples per column keeps the steep parts joined up */
    def curve(f: Double => Double) = (0 until n).map { i =>
      val x = 15.0 * i / (n - 1)
      (x, f(x))
    }
    /* output drifts over the fight and dips between rounds */
    def thrown(x: Double) =
      p.start + p.fade * x + 5 * math.cos(2 * math.Pi * (x + p.start) / 5) -
        6 * math.exp(-math.pow(x - 5, 2)) - 6 * math.exp(-math.pow(x - 10, 2))
    def landed(x: Double) = p.accuracy * thrown(x) + 3 * math.sin(2 * math.Pi * x / 3)
    /* the axis, its labels and the legend take 4 rows */
    plot(pw, math.max(2, h - 4))(
      Series(curve(thrown), "thrown").color(Color.Cyan),
      Series(curve(landed), "landed").color(Color.BrightBlack)
    )
  }

  def main(args: Array[String]): Unit = FocusDemo.run(quitKeys = Seq(Key.Escape))
}
