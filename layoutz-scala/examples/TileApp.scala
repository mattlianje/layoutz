import layoutz._
import scala.collection.immutable.SortedMap
import scala.sys.process._
import scala.util.Try

/* A tiling workspace of agent chats, one per tile. The replies are canned, but the shell commands
 * the agent runs are real.
 *
 *   Ctrl-N       split the focused tile and open a new session
 *   Ctrl-W       close the focused tile
 *   Ctrl-F       zoom the focused tile (again to unzoom)
 *   Ctrl-P       fuzzy-find sessions, files, symbols and commits
 *   Tab / click  move focus
 *   Ctrl-D       quit
 *
 * Run with make run-TileApp. To split top/bottom first: ./mill -i examples.TileApp.run --stacked */
object TileApp {

  def main(args: Array[String]): Unit =
    new TileApp(if (args.contains("--stacked")) Dir.Stacked else Dir.Beside)
      .run(quitKeys = Seq(Key.Ctrl('D')))

  /* ---- Tiling ---- */

  sealed trait Dir {
    def flip: Dir = if (this == Dir.Beside) Dir.Stacked else Dir.Beside
  }
  object Dir {
    case object Beside extends Dir
    case object Stacked extends Dir
  }

  /* A split has a resting ratio and the ratio it's drawn at, which eases toward where it should be:
   * that is what animates new tiles and zooming */
  sealed trait Tiling {
    def leaves: List[Int] = this match {
      case Tile(i)              => List(i)
      case Split(_, _, _, a, b) => a.leaves ++ b.leaves
    }
  }
  final case class Tile(id: Int) extends Tiling
  final case class Split(dir: Dir, rest: Double, at: Double, a: Tiling, b: Tiling) extends Tiling

  /* The new tile goes second, starting at no size and sliding in */
  def grow(dir: Dir, i: Int, added: Int, t: Tiling): Tiling = t match {
    case Tile(`i`)            => Split(dir, 0.5, 1, Tile(i), Tile(added))
    case Split(d, r, c, a, b) => Split(d, r, c, grow(dir, i, added, a), grow(dir, i, added, b))
    case other                => other
  }

  /* Its sibling gets the space */
  def close(i: Int, t: Tiling): Tiling = t match {
    case Split(_, _, _, Tile(`i`), b) => b
    case Split(_, _, _, a, Tile(`i`)) => a
    case Split(d, r, c, a, b)         => Split(d, r, c, close(i, a), close(i, b))
    case other                        => other
  }

  /* Zoomed, every split above the focused tile opens all the way towards it */
  def target(zoomed: Boolean, focus: Int, s: Split): Double =
    if (zoomed && s.a.leaves.contains(focus)) 1
    else if (zoomed && s.b.leaves.contains(focus)) 0
    else s.rest

  val EaseRate = 14.0

  def ease(dt: Double, zoomed: Boolean, focus: Int, t: Tiling): Tiling = t match {
    case s @ Split(d, r, c, a, b) =>
      val to = target(zoomed, focus, s)
      val moved = to + (c - to) * math.exp(-EaseRate * dt)
      val at = if (math.abs(moved - to) < 0.002) to else moved
      Split(d, r, at, ease(dt, zoomed, focus, a), ease(dt, zoomed, focus, b))
    case tile => tile
  }

  def settled(zoomed: Boolean, focus: Int, t: Tiling): Boolean = t match {
    case s @ Split(_, _, c, a, b) =>
      c == target(zoomed, focus, s) && settled(zoomed, focus, a) && settled(zoomed, focus, b)
    case _ => true
  }

  /* Each split turns the other way from its parent, so tiles spiral inwards (bspwm's dwindle) */
  def splitDir(dir: Dir, i: Int, t: Tiling): Dir = t match {
    case Split(d, _, _, a, b) => splitDir(d.flip, i, if (a.leaves.contains(i)) a else b)
    case _                    => dir
  }

  /* ---- Agent sessions ---- */

  /* What the agent is going to do */
  sealed trait Step
  final case class Think(ticks: Int) extends Step
  final case class Say(text: String) extends Step
  final case class Run(cmd: String) extends Step
  final case class Edit(file: String, diff: List[String]) extends Step

  /* What's already in the transcript */
  sealed trait Entry
  final case class You(text: String) extends Entry
  final case class Said(text: String) extends Entry
  final case class Ran(cmd: String, out: Option[List[String]]) extends Entry
  final case class Edited(file: String, diff: List[String]) extends Entry

  final case class Chat(
      input: String = "",
      past: Vector[Entry] = Vector.empty,
      script: List[Step] = Nil,
      typed: Int = 0,
      scrolled: Int = 0
  ) {
    def topic: String = past.collectFirst { case You(q) => q }.getOrElse("new session")

    def status: String = script.headOption match {
      case Some(Think(_))   => "thinking"
      case Some(Say(_))     => "writing"
      case Some(Run(_))     => "running"
      case Some(Edit(_, _)) => "editing"
      case None             => if (past.isEmpty) "" else "idle"
    }
  }

  def addEntry(e: Entry, c: Chat): Chat = c.copy(past = c.past :+ e)

  def label(i: Int, c: Chat): String = s"#$i ${c.topic}"

  val suggestions: Vector[String] = Vector(
    "is there a space leak in the stream loop?",
    "how does zooming animate?",
    "what changed lately?"
  )

  def replyTo(q: String): List[Step] = {
    def has(k: String) = q.toLowerCase.contains(k)
    if (has("leak"))
      List(
        Think(16),
        Say("Checking how a transcript grows."),
        Run("grep -n -A1 '^  def addEntry' examples/TileApp.scala"),
        Think(10),
        Say(
          "No leak: past is a Vector, so each append is effectively constant time, and an old " +
            "model is garbage once the next one is in. The stream itself only ticks while an agent is busy:"
        ),
        Run("grep -n 'everyMs[(]' examples/TileApp.scala"),
        Say("so an idle workspace doesn't wake up at all.")
      )
    else if (has("zoom") || has("anim"))
      List(
        Think(14),
        Say("Let me find where the zoom is animated."),
        Run("grep -n -A7 '^  def ease' examples/TileApp.scala"),
        Think(8),
        Say(
          "Splits ease toward their target at a rate of 14 per second, one Sub.time.everyFrame " +
            "message at a time. Bumping it to 22 makes zooming snappier without looking jumpy:"
        ),
        Edit("examples/TileApp.scala", List("-  val EaseRate = 14.0", "+  val EaseRate = 22.0")),
        Say("For scale, this whole demo is"),
        Run("wc -l examples/TileApp.scala")
      )
    else if (has("big") || has("size") || has("lines"))
      List(
        Think(10),
        Say("Counting the library and its examples."),
        Run("wc -l src/*.scala examples/*.scala | sort -n | tail -6"),
        Say("No dependencies beyond the Scala standard library.")
      )
    else
      List(
        Think(10),
        Say("Here's the recent history of this branch."),
        Run("git log --oneline -8"),
        Run("git diff --stat"),
        Say("Want me to dig into any of these?")
      )
  }

  /* Run a command for the agent, stdout and stderr together */
  def shell(cmd: String): List[String] =
    Try((Seq("sh", "-c", cmd + " 2>&1") #< noInput).lazyLines_!.toList)
      .fold(e => List(e.toString), identity)

  /* Run a command for ourselves, nothing if it fails */
  def stdoutOf(cmd: String): List[String] =
    Try((Seq("sh", "-c", cmd) #< noInput).!!(ProcessLogger(_ => ())).linesIterator.toList)
      .getOrElse(Nil)

  /* so a command can't read the keys meant for the app */
  private def noInput = new java.io.ByteArrayInputStream(Array.emptyByteArray)

  /* ---- Ctrl-P ---- */

  /* Fuzzy match: the query's letters must appear in order. Gaps cost, starting a word is a bonus,
   * and long or late matches cost a little. Returns the cheapest match's cost and positions */
  def fuzzy(query: String, s: String): Option[(Int, List[Int])] =
    if (query.isEmpty) Some((0, Nil))
    else {
      val q = query.toLowerCase
      val lower = s.toLowerCase
      def wordStart(i: Int) =
        i == 0 || !s(i - 1).isLetterOrDigit || (s(i - 1).isLower && s(i).isUpper)

      @annotation.tailrec
      def walk(qi: Int, i: Int, prev: Int, cost: Int, hits: List[Int]): Option[(Int, List[Int])] =
        if (qi == q.length) Some((cost + s.length / 10 + math.min(4, hits.last), hits.reverse))
        else if (i == s.length) None
        else if (lower(i) == q(qi)) {
          val gap = if (prev < 0) 0 else 2 * (i - prev - 1)
          val bonus = if (wordStart(i)) 3 else 0
          walk(qi + 1, i + 1, i, cost + gap - bonus, i :: hits)
        } else walk(qi, i + 1, prev, cost, hits)

      s.indices.filter(lower(_) == q(0)).flatMap(walk(0, _, -1, 0, Nil)).minByOption(_._1)
    }

  /* Picking a session jumps to it; anything else is mentioned in the focused session */
  sealed trait Kind
  final case class Session(id: Int) extends Kind
  case object File extends Kind
  case object Symbol extends Kind
  case object Commit extends Kind

  /* `key` is what the query matches; `extra` is shown after it, e.g. a signature */
  final case class Item(kind: Kind, key: String, extra: String, tag: String)

  final case class Palette(query: String, picked: Int)

  /* Files in the repo, defs in the library and examples, and the git log */
  def loadIndex(): Vector[Item] = {
    val files = stdoutOf("git -C .. ls-files --cached --others --exclude-standard")
      .filterNot(_.exists("#~".contains(_))) /* editor autosaves and backups */
      .map(Item(File, _, "", "file"))
    val defs = stdoutOf(
      "grep -HE '^ *(final |private |override )*def [a-zA-Z]' src/*.scala examples/*.scala"
    )
      .flatMap(symbol)
    val commits = stdoutOf("git log --format='%h %s'").map(Item(Commit, _, "", "commit"))
    (files ++ defs ++ commits).toVector
  }

  /* "src/Layoutz.scala:  def row[M](elements: View[M]*): Row[M] = ..." is row, tagged Layoutz */
  private def symbol(line: String): Option[Item] = line.split(":", 2) match {
    case Array(path, decl) =>
      val sig = decl.trim.split("def ", 2).last.split(" = ", 2).head
      val name = sig.takeWhile(c => c.isLetterOrDigit || c == '_')
      val module = path.split('/').last.takeWhile(_ != '.')
      if (name.isEmpty) None else Some(Item(Symbol, name, sig.drop(name.length), module))
    case _ => None
  }

  /* ---- App ---- */

  final case class Model(
      tiling: Tiling,
      chats: SortedMap[Int, Chat],
      focus: Int,
      nextId: Int,
      zoomed: Boolean,
      palette: Option[Palette],
      lastFrame: Option[Double],
      tick: Int,
      index: Vector[Item]
  ) {
    def items: Vector[Item] =
      chats.toVector.map { case (i, c) => Item(Session(i), label(i, c), "", c.status) } ++ index

    def matches(q: String): Vector[(Item, List[Int])] =
      items.flatMap(it => fuzzy(q, it.key).map { case (cost, hits) => (cost, (it, hits)) })
        .sortBy(_._1)
        .map(_._2)

    def onChat(i: Int)(f: Chat => Chat): Model =
      copy(chats = chats.get(i).fold(chats)(c => chats.updated(i, f(c))))
  }

  sealed trait Msg
  case object NewTile extends Msg
  case object CloseTile extends Msg
  case object Zoom extends Msg
  final case class Focused(name: String) extends Msg
  final case class FocusOn(tile: Int) extends Msg
  final case class Frame(t: Double) extends Msg
  case object Stream extends Msg
  final case class Typed(tile: Int, key: Key) extends Msg
  final case class Scroll(tile: Int, by: Int) extends Msg
  final case class ToolDone(tile: Int, out: List[String]) extends Msg
  case object OpenPalette extends Msg
  final case class PaletteKey(key: Key) extends Msg
  final case class Pick(item: Item) extends Msg
  final case class Indexed(items: Vector[Item]) extends Msg

  def name(i: Int): String = s"tile$i"

  /* ---- View ---- */

  val ink = Color.True(212, 216, 232)
  val faint = Color.True(108, 116, 148)
  val sky = Color.True(122, 200, 255)
  val amber = Color.True(250, 200, 110)
  val good = Color.True(130, 220, 150)
  val bad = Color.True(245, 120, 120)
  val rimOff = Color.True(64, 70, 96)
  val strip = Color.True(44, 46, 64)

  def ln(c: Color, s: String): Element = Text(s).color(c)

  def spinChar(n: Int): Char = "⠋⠙⠹⠸⠼⠴⠦⠧⠇⠏" (n % 10)

  /* Words to lines of at most `w`; a word longer than that is cut */
  def wrapText(w: Int, s: String): List[String] =
    s.split(' ').filter(_.nonEmpty).map(_.take(w)).foldLeft(List.empty[String]) {
      case (cur :: done, word) if cur.length + 1 + word.length <= w => s"$cur $word" :: done
      case (lines, word)                                            => word :: lines
    } match {
      case Nil   => List("")
      case lines => lines.reverse
    }
}

final class TileApp(firstSplit: TileApp.Dir) extends LayoutzApp[TileApp.Model, TileApp.Msg] {
  import TileApp._

  def init = (
    Model(Tile(0), SortedMap(0 -> Chat()), 0, 1, false, None, None, 0, Vector.empty),
    Cmd.batch(Cmd.focus(name(0)), Cmd.task(loadIndex())(r => Indexed(r.getOrElse(Vector.empty))))
  )

  def update(msg: Msg, m: Model): (Model, Cmd[Msg]) = msg match {
    case NewTile =>
      val i = m.nextId
      val dir = splitDir(firstSplit, m.focus, m.tiling)
      val tiling = grow(dir, m.focus, i, m.tiling)
      (m.copy(tiling, m.chats.updated(i, Chat()), i, i + 1, zoomed = false), Cmd.focus(name(i)))

    case CloseTile if m.tiling.leaves.length == 1 => m
    case CloseTile =>
      val tiling = close(m.focus, m.tiling)
      /* the tile before the closed one, or the first if there isn't one */
      val before = m.tiling.leaves.takeWhile(_ != m.focus).reverse
      val f = (before ++ tiling.leaves).headOption.getOrElse(0)
      (m.copy(tiling, m.chats - m.focus, f, zoomed = false), Cmd.focus(name(f)))

    case Zoom => m.copy(zoomed = !m.zoomed)

    case Focused(n) => n.stripPrefix("tile").toIntOption.fold(m)(i => m.copy(focus = i))
    case FocusOn(i) => (m.copy(focus = i, palette = None), Cmd.focus(name(i)))

    case Frame(t) =>
      val dt = m.lastFrame.fold(1.0 / 60)(t0 => math.min(0.05, t - t0))
      val tiling = ease(dt, m.zoomed, m.focus, m.tiling)
      val done = settled(m.zoomed, m.focus, tiling)
      m.copy(tiling = tiling, lastFrame = if (done) None else Some(t))

    case Stream =>
      val stepped = m.chats.map { case (i, c) => i -> advance(i, c) }
      (
        m.copy(chats = stepped.map { case (i, (c, _)) => i -> c }, tick = m.tick + 1),
        Cmd.batch(stepped.values.map(_._2).toSeq: _*)
      )

    case Typed(i, k)      => m.onChat(i)(typeKey(k))
    case Scroll(i, d)     => m.onChat(i)(c => c.copy(scrolled = math.max(0, c.scrolled - d)))
    case ToolDone(i, out) => m.onChat(i)(toolDone(out))

    case OpenPalette =>
      if (m.palette.isEmpty) (m.copy(palette = Some(Palette("", 0))), Cmd.focus("palette"))
      else (m.copy(palette = None), Cmd.focus(name(m.focus)))

    case PaletteKey(k) => m.palette.fold((m, Cmd.none[Msg]))(paletteKey(k, _, m))

    case Pick(it) =>
      def mention(s: String) = m.onChat(m.focus)(c => c.copy(input = c.input + s + " "))
      val picked = it.kind match {
        case Session(i) => m.copy(focus = i)
        case File       => mention("@" + it.key)
        case Symbol     => mention(it.key)
        case Commit     => mention(it.key.takeWhile(_ != ' '))
      }
      (picked.copy(palette = None), Cmd.focus(name(picked.focus)))

    case Indexed(items) => m.copy(index = items)
  }

  /* One tick of an agent: think, type a few more characters, or start a command, which reports
   * back with ToolDone */
  private def advance(i: Int, c: Chat): (Chat, Cmd[Msg]) = {
    def next(rest: List[Step]) = c.copy(script = rest, typed = 0)
    c.script match {
      case Think(n) :: rest =>
        (if (c.typed < n) c.copy(typed = c.typed + 1) else next(rest), Cmd.none)
      case Say(s) :: rest =>
        (
          if (c.typed < s.length) c.copy(typed = c.typed + 3) else addEntry(Said(s), next(rest)),
          Cmd.none
        )
      case Run(cmd) :: _ if c.typed == 0 =>
        (
          addEntry(Ran(cmd, None), c.copy(typed = 1)),
          Cmd.task(shell(cmd))(r => ToolDone(i, r.fold(List(_), identity)))
        )
      case Edit(file, diff) :: rest => (addEntry(Edited(file, diff), next(rest)), Cmd.none)
      case _                        => (c, Cmd.none)
    }
  }

  /* Fill in the output of the command that's running */
  private def toolDone(out: List[String])(c: Chat): Chat = c.past.lastOption match {
    case Some(Ran(cmd, None)) =>
      c.copy(past = c.past.init :+ Ran(cmd, Some(out)), script = c.script.drop(1), typed = 0)
    case _ => c
  }

  private def typeKey(k: Key)(c: Chat): Chat = k match {
    case Key.Char(ch)  => c.copy(input = c.input + ch)
    case Key.Backspace => c.copy(input = c.input.dropRight(1))
    case Key.Enter if c.input.nonEmpty && c.script.isEmpty =>
      addEntry(You(c.input), c).copy(input = "", script = replyTo(c.input), typed = 0, scrolled = 0)
    case _ => c
  }

  private def paletteKey(k: Key, p: Palette, m: Model): (Model, Cmd[Msg]) = {
    lazy val found = m.matches(p.query)
    def setQuery(q: String) = m.copy(palette = Some(Palette(q, 0)))
    k match {
      case Key.Char(ch)  => (setQuery(p.query + ch), Cmd.none)
      case Key.Backspace => (setQuery(p.query.dropRight(1)), Cmd.none)
      case Key.Up | Key.Down =>
        val by = if (k == Key.Up) -1 else 1
        val i = math.max(0, math.min(found.length - 1, p.picked + by))
        (m.copy(palette = Some(p.copy(picked = i))), Cmd.none)
      case Key.Escape => (m.copy(palette = None), Cmd.focus(name(m.focus)))
      case Key.Enter  => found.lift(p.picked).fold((m, Cmd.none[Msg]))(f => update(Pick(f._1), m))
      case _          => (m, Cmd.none)
    }
  }

  def subscriptions(m: Model): Sub[Msg] = {
    val busy = m.chats.values.exists(_.script.nonEmpty)
    val animating = !settled(m.zoomed, m.focus, m.tiling)
    Sub.batch(
      Sub.onKeyPress {
        case Key.Ctrl('W') => Some(CloseTile)
        case Key.Ctrl('F') => Some(Zoom)
        case Key.Ctrl('P') => Some(OpenPalette)
        case _             => None
      },
      Sub.onFocus(Focused(_)),
      if (busy) Sub.time.everyMs(30, Stream) else Sub.none,
      if (animating) Sub.time.everyFrame(Frame(_)) else Sub.none
    )
  }

  def view(m: Model): View[Msg] = sized[Msg] { (w, h) =>
    val tiles = vstack(drawTiling(pane(m), w, h - 1, m.tiling), statusBar(m, w))
    m.palette.fold(tiles)(p => overlay(tiles.style(Style.Dim), paletteView(m, w, p)))
  }.fill

  /* The tiling drawn into exactly w x h cells */
  private def drawTiling(
      pane: (Int, Int, Int) => View[Msg],
      w: Int,
      h: Int,
      t: Tiling
  ): View[Msg] = {
    def cut(c: Double, n: Int) = math.max(0, math.min(n, math.round(c * n).toInt))
    /* a side squeezed to no rows can't be drawn, but its tiles must stay in the focus order */
    def hidden(t: Tiling) = row(t.leaves.map(i => Text("").focusable(name(i))): _*).gap(0)
    t match {
      case Tile(i) => pane(i, w, h)
      case Split(Dir.Beside, _, c, a, b) =>
        val k = cut(c, w)
        row(drawTiling(pane, k, h, a), drawTiling(pane, w - k, h, b)).gap(0)
      case Split(Dir.Stacked, _, c, a, b) =>
        val k = cut(c, h)
        if (k == 0) row(hidden(a), drawTiling(pane, w, h, b)).gap(0)
        else if (k == h) row(drawTiling(pane, w, h, a), hidden(b)).gap(0)
        else vstack(drawTiling(pane, w, k, a), drawTiling(pane, w, h - k, b))
    }
  }

  private def statusBar(m: Model, w: Int): View[Msg] = {
    val title = s" agents · ${m.chats.size}${if (m.zoomed) " · zoomed " else " "}"
    val hints = "  ^N new  ^P find  ^F zoom  ^W close  Tab/click focus  ^D quit"
    row(
      Text(title).style(Style.Reverse).color(sky),
      ln(faint, hints.padTo(w - title.length, ' ').take(w - title.length))
    )
      .gap(0)
  }

  private def pane(m: Model)(i: Int, w: Int, h: Int): View[Msg] = m.chats.get(i) match {
    case Some(c) if w >= 12 && h >= 4 =>
      val active = m.focus == i && m.palette.isEmpty
      val title = s" ${if (active) "● " else ""}${label(i, c)} ".take(w - 6)
      val hint = suggestions(i % suggestions.length)
      box(title)(chatView(active, m.tick, hint, w - 4, h - 2, c): _*)
        .border(Border.Round)
        .color(if (active) sky else rimOff)
        .fixedWidth(w)
        .fixedHeight(h)
        .focusable(name(i))
        .onClick(FocusOn(i))
        .onKey(tileKey(i))
        .onScroll(Scroll(i, _))
    /* too small to draw, but it still needs to be focusable */
    case _ => Text("").focusable(name(i)).fixedWidth(w).fixedHeight(h)
  }

  private def tileKey(i: Int): PartialFunction[Key, Msg] = {
    case Key.Ctrl('N')                                 => NewTile
    case k @ (Key.Char(_) | Key.Backspace | Key.Enter) => Typed(i, k)
  }

  /* A session drawn into exactly w x h: transcript, a rule, then the prompt */
  private def chatView(
      active: Boolean,
      spin: Int,
      hint: String,
      w: Int,
      h: Int,
      c: Chat
  ): Seq[Element] = {
    val room = math.max(0, h - 2)
    val inProgress = c.script.headOption match {
      case Some(Think(_)) => List(ln(amber, s"${spinChar(spin)} thinking"))
      case Some(Say(s))   => wrapText(w, s.take(c.typed) + "▌").map(ln(ink, _))
      case _              => Nil
    }
    val lines =
      if (c.past.isEmpty) wrapText(w, "Try: " + hint).map(ln(faint, _))
      else c.past.flatMap(entry(w, spin)) ++ inProgress
    val shown = lines.dropRight(c.scrolled).takeRight(room)
    val prompt =
      row(ln(sky, "› "), ln(ink, c.input.takeRight(w - 3) + (if (active) "█" else ""))).gap(0)
    shown ++ Seq.fill(room - shown.length)(Text("")) ++ Seq(ln(rimOff, "─" * w), prompt)
  }

  private def entry(w: Int, spin: Int)(e: Entry): List[Element] = {
    def diffLine(l: String) =
      ln(if (l.startsWith("+")) good else if (l.startsWith("-")) bad else faint, s"  │ $l".take(w))
    e match {
      case You(s) =>
        wrapText(w - 3, s).zipWithIndex.map { case (l, n) =>
          sent(w, if (n == 0) "› " else "  ", l)
        } :+ Text("")
      case Said(s)        => wrapText(w, s).map(ln(ink, _)) :+ Text("")
      case Ran(cmd, None) => List(ln(amber, s"${spinChar(spin)} bash  $cmd".take(w)))
      case Ran(cmd, Some(out)) =>
        (ln(good, s"✓ bash  $cmd".take(w)) :: out.map(l => ln(faint, s"  │ $l".take(w)))) :+ Text(
          ""
        )
      case Edited(file, diff) =>
        (ln(sky, s"✎ edit  $file".take(w)) :: diff.map(diffLine)) :+ Text("")
    }
  }

  /* One line of something you sent, on a strip the width of the tile */
  private def sent(w: Int, lead: String, s: String): Element =
    row(ln(sky, " " + lead), ln(ink, s.padTo(w - 1 - lead.length, ' '))).gap(0).colorBg(strip)

  private def paletteView(m: Model, w: Int, p: Palette): View[Msg] = {
    val innerW = math.max(24, math.min(76, w - 10))
    val found = m.matches(p.query)
    val count = s"${found.length}/${m.items.length}"
    val spaces = math.max(1, innerW - 3 - p.query.length - count.length)
    val header =
      row(ln(sky, "› "), ln(ink, p.query + "█"), Text(" " * spaces), ln(faint, count)).gap(0)
    val visible = 12
    val top = math.max(0, p.picked - visible + 1)
    val listed: Seq[View[Msg]] =
      if (found.isEmpty) Seq(ln(faint, "nothing matches"))
      else found.slice(top, top + visible).zipWithIndex.map { case (r, n) =>
        paletteRow(innerW, top + n == p.picked, r)
      }
    /* a fixed height, so the box doesn't jump around as you type */
    val rows = listed ++ Seq.fill(visible - listed.length)(Text(""))
    box(" find ")(header +: ln(rimOff, "─" * innerW) +: rows: _*)
      .border(Border.Round)
      .color(sky)
      .fixedWidth(innerW + 4)
      .focusable("palette")
      .onKey { case k if !k.isInstanceOf[Key.Ctrl] => PaletteKey(k) }
  }

  private def paletteRow(innerW: Int, isPicked: Boolean, found: (Item, List[Int])): View[Msg] = {
    val (it, hits) = found
    val room = innerW - it.tag.length - 3
    val shown = (it.key + it.extra).take(room)
    def shade(j: Int) =
      if (hits.contains(j)) amber
      else if (j >= it.key.length) rimOff
      else if (isPicked) ink
      else faint
    val tagColor = it.kind match {
      case Session(_) if it.tag != "idle" => good
      case Symbol                         => sky
      case _                              => faint
    }
    row(
      if (isPicked) ln(sky, "▌ ") else Text("  "),
      row(shown.zipWithIndex.map { case (ch, j) => ln(shade(j), ch.toString) }: _*).gap(0),
      Text(" " * (room - shown.length + 1)),
      ln(tagColor, it.tag)
    ).gap(0).onClick(Pick(it))
  }
}
