package layoutz

object EventsSpecs {
  sealed trait Msg
  case object Inc extends Msg
  case object Dec extends Msg
  final case class Wheel(d: Int) extends Msg
  final case class Moved(to: Viewport) extends Msg
}

class EventsSpecs extends munit.FunSuite {
  import EventsSpecs._

  /* ---- these only need to compile: message types inferred through String => Text ---- */

  val plain: Element =
    layout("a", box("t")("x", "y").border(Border.Double), kv("k" -> "v"))
  val mixed: View[Msg] =
    layout("title", row(button("-", Dec), "0", button("+", Inc)))
  def view(n: Int): View[Msg] = layout(
    "Counter",
    box("c")(s"n = $n", button("+", Inc)).border(Border.Round),
    Text("hi").color(Color.Red).center(),
    section("s")(ul("a", button("b", Dec))),
    kv("key" -> button("v", Inc))
  )
  val borderUnderColor: View[Msg] =
    box("x")("a").color(Color.Red).border(Border.Thick).onClick(Inc)
  val stringRows: Element = table(Seq("A", "B"), Seq(Seq("1", "2")))
  val legacyApp: Element = layout(Seq("a", "b"): _*)
  val focusStyled: View[Msg] =
    box("a")("x").focusable("a").focusStyle(_.color(Color.Cyan).border(Border.Double))
  val borderAnyView: View[Msg] = button("x", Inc).focusStyle(_.border(Border.Double))
  /* String's own map still wins over View.mapMsg via String => Text */
  val bytes: Seq[Byte] = "ab".map(_.toByte)

  /* ---- placement ---- */

  private def same[M](v: View[M]): Unit = assertEquals(v.draw.text, v.render)

  test("button sends on click, nothing outside it") {
    val b = button("go", Inc)
    same(b)
    assertEquals(b.clickAt(0, 0), Some(Inc))
    assertEquals(b.clickAt(0, 3), Some(Inc))
    assertEquals(b.clickAt(0, 4), None)
    assertEquals(b.clickAt(1, 0), None)
  }

  test("row places children left to right with one space") {
    val v = row(button("-", Dec), "0", button("+", Inc))
    same(v)
    assertEquals(v.clickAt(0, 1), Some(Dec))
    assertEquals(v.clickAt(0, 4), None)
    assertEquals(v.clickAt(0, 7), Some(Inc))
  }

  test("gap sets the columns between a row's children") {
    val v = row(button("-", Dec), "0", button("+", Inc)).gap(0)
    same(v)
    assertEquals(v.render.replaceAll("\u001b\\[[0-9;]*m", ""), " - 0 + ")
    assertEquals(v.clickAt(0, 2), Some(Dec))
    assertEquals(v.clickAt(0, 3), None)
    assertEquals(v.clickAt(0, 4), Some(Inc))
    assertEquals(row("a", "b").gap(3).render, "a   b")
  }

  test("layout stacks children top to bottom") {
    val v = layout("title", "sub\ntitle", button("a", Inc))
    same(v)
    assertEquals(v.clickAt(3, 0), Some(Inc))
    assertEquals(v.clickAt(2, 0), None)
  }

  test("box content sits inside the border") {
    val v = box("t")(button("x", Inc))
    same(v)
    assertEquals(v.clickAt(1, 2), Some(Inc))
    assertEquals(v.clickAt(0, 2), None)
    assertEquals(v.clickAt(1, 0), None)
  }

  test("a border reaches the box under any decoration") {
    val boxed = box("t")("x")
    assertEquals(
      boxed.colorBg(Color.Blue).color(Color.Red).border(Border.Double).render,
      boxed.border(Border.Double).colorBg(Color.Blue).color(Color.Red).render
    )
    assertEquals(
      boxed.onClick(Inc).mapMsg(identity).color(Color.Red).border(Border.Double).render,
      boxed.border(Border.Double).color(Color.Red).render
    )
  }

  test("innermost handler wins, outer catches the rest") {
    val v = box("b")(button("x", Inc)).onClick(Dec)
    assertEquals(v.clickAt(1, 2), Some(Inc))
    assertEquals(v.clickAt(0, 0), Some(Dec))
  }

  test("auto-centred buttons stay centred and clickable") {
    val v = layout(
      "wide line here",
      button("x", Inc).center(),
      Text("y").center().onClick(Dec)
    )
    same(v)
    assertEquals(v.render.split('\n')(2), "       y      ")
    assertEquals(v.clickAt(1, 6), Some(Inc))
    assertEquals(v.clickAt(1, 0), None)
    assertEquals(v.clickAt(2, 7), Some(Dec))
  }

  test("table cells") {
    val v = table(Seq("A", "B"), Seq(Seq[View[Msg]]("1", button("go", Inc))))
    same(v)
    /* │ 1 │  go  │  on the row after top border, header and separator */
    assertEquals(v.clickAt(3, 6), Some(Inc))
    assertEquals(v.clickAt(3, 2), None)
  }

  test("key-value values line up after the keys") {
    val v = kv("key" -> button("v", Inc), "k" -> "w")
    same(v)
    assertEquals(v.clickAt(0, 5), Some(Inc))
    assertEquals(v.clickAt(0, 0), None)
  }

  test("wrappers shift hits") {
    val b = button("x", Inc)
    def check(v: View[Msg], row: Int, col: Int): Unit = {
      same(v)
      assertEquals(v.clickAt(row, col), Some(Inc), v.render)
    }
    check(b.pad(2), 2, 2)
    check(b.margin("[>]"), 0, 4)
    check(ul("a", b), 1, 2)
    check(ol("a", b), 1, 3)
    check(section("S")(b), 1, 0)
    check(statusCard("label", b), 2, 2)
    check(columns("abc", b), 0, 5)
    check(banner(b), 1, 2)
    check(b.center(11), 0, 4)
    check(b.rightAlign(10), 0, 7)
    check(b.color(Color.Red).style(Style.Bold), 0, 1)
    check(b.underline(), 0, 1)
    check(rowTight("ab", b), 0, 2)
    check(tightRow("ab", b), 0, 2)
    check(form("F", b), 1, 0)
  }

  test("truncation clips the region to what is still on screen") {
    val v = truncate(2)(button("xyz", Inc))
    same(v)
    assertEquals(v.clickAt(0, 1), Some(Inc))
    assertEquals(v.clickAt(0, 3), None)
  }

  test("reflowed text drops its regions") {
    val v = wrap(Text("aaa bbb").onClick(Inc), 3)
    same(v)
    assertEquals(v.clickAt(0, 0), None)
    assertEquals(wrap(Text("aa").onClick(Inc), 3).clickAt(0, 0), Some(Inc))
  }

  test("scroll goes to the innermost scroll handler") {
    val v = box("b")(Text("x").onScroll(Wheel(_)), button("y", Inc))
    assertEquals(v.scrollAt(1, 1, 2), Some(Wheel(1)))
    assertEquals(v.scrollAt(-1, 1, 2), Some(Wheel(-1)))
    assertEquals(v.scrollAt(1, 2, 2), None)
    assertEquals(v.clickAt(1, 2), None)
  }

  test("mapMsg embeds a child component's messages") {
    val child: View[Int] = row(button("a", 1), button("b", 2))
    val parent: View[String] = box("p")(child.mapMsg(n => s"child $n"))
    assertEquals(parent.clickAt(1, 6), Some("child 2"))
  }

  test("plain elements have no regions") {
    assertEquals(plain.draw.hits, Nil)
    assertEquals(plain.clickAt(0, 0), None)
  }

  /* ---- focus ---- */

  private def pane(name: String, msg: Msg): View[Msg] =
    box(name)("x").focusable(name).onKey { case Key.Up => msg }

  test("focusables in screen order") {
    val v = layout(row(pane("a", Inc), pane("b", Dec)), pane("c", Inc))
    assertEquals(v.focusOrder, List("a", "b", "c"))
    assertEquals(plain.focusOrder, Nil)
  }

  test("keys inside a focusable only reach it while it has focus") {
    val v = row(pane("a", Inc), pane("b", Dec))
    assertEquals(v.pressKey(Key.Up, "a"), Some(Inc))
    assertEquals(v.pressKey(Key.Up, "b"), Some(Dec))
    assertEquals(v.pressKey(Key.Up), None)
    assertEquals(v.pressKey(Key.Down, "a"), None)
  }

  test("onKey belongs to the focusable it wraps or is wrapped in") {
    val outside = Text("x").focusable("a").onKey { case Key.Up => Inc }
    val inside = Text("x").onKey { case Key.Up => Inc }.focusable("a")
    for (v <- List(outside, inside)) {
      assertEquals(v.pressKey(Key.Up, "a"), Some(Inc))
      assertEquals(v.pressKey(Key.Up, "b"), None)
    }
  }

  test("keys the focused view doesn't take go to handlers outside every focusable") {
    val v = layout(pane("a", Inc)).onKey {
      case Key.Up        => Dec
      case Key.Char('r') => Wheel(0)
    }
    assertEquals(v.pressKey(Key.Up, "a"), Some(Inc))
    assertEquals(v.pressKey(Key.Char('r'), "a"), Some(Wheel(0)))
    assertEquals(v.pressKey(Key.Up), Some(Dec))
  }

  test("a viewport in a focusable scrolls by key only while focused") {
    val lines = (1 to 5).map(i => Text(s"line $i"))
    val v = row(
      viewport(Viewport.Top, Moved(_))(lines: _*).fixedHeight(2).focusable("log"),
      pane("b", Inc)
    )
    assertEquals(v.pressKey(Key.Down, "log"), Some(Moved(Viewport(1))))
    assertEquals(v.pressKey(Key.Down, "b"), None)
  }

  test("focusStyle applies while focused, outside or inside the focusable") {
    val plainBox = box("a")("x")
    val focused = plainBox.border(Border.Double).render
    val outside = plainBox.focusable("a").focusStyle(_.border(Border.Double))
    val inside = plainBox.focusStyle(_.border(Border.Double)).focusable("a")
    for (v <- List(outside, inside)) {
      assertEquals(v.draw(Room(focus = Some("a"))).text, focused)
      assertEquals(v.draw(Room(focus = Some("b"))).text, plainBox.render)
      assertEquals(v.render, plainBox.render)
    }
  }

  test("focus reaches through containers that draw their children at natural size") {
    val v = section("s")(ul(kv("k" -> Text("x").focusable("a").focusStyle(_.color(Color.Red)))))
    assert(v.draw(Room(focus = Some("a"))).text.contains(Color.Red.code), v.render)
  }

  test("a click lands on the innermost focusable under it") {
    val v = row(Text("aa").focusable("a"), box("b")(Text("c").focusable("c")).focusable("b"))
    assertEquals(v.draw.focusAt(0, 1), Some("a"))
    assertEquals(v.draw.focusAt(0, 4), Some("b"))
    assertEquals(v.draw.focusAt(1, 5), Some("c"))
  }

  test("a focusable auto-centred view stays centred") {
    val v = layout("wide line here", Text("y").center().focusable("y"))
    assertEquals(v.render.split('\n')(1), "       y      ")
    assertEquals(v.focusOrder, List("y"))
  }

  /* ---- overlay ---- */

  test("overlay centres the top view and its clicks win where it covers") {
    val v = overlay(layout("abcdefg", "hijklmn", "opqrstu").onClick(Dec), Text("x").onClick(Inc))
    same(v)
    assertEquals(v.render, "abcdefg\nhijxlmn\nopqrstu")
    assertEquals(v.clickAt(1, 3), Some(Inc))
    assertEquals(v.clickAt(1, 0), Some(Dec))
    assertEquals(v.clickAt(0, 3), Some(Dec))
  }

  test("overlay blanks a wide character it cuts in half") {
    assertEquals(overlay(Text("日本語"), Text("x")).render, "日x 語")
  }

  test("the base's colour stops under the top and picks up after it") {
    val c = Screen.frame(overlay(Text("abcdefg").color(Color.Red), Text("x")).draw, 0, 0, 0)
    assertEquals((0 until 7).map(c.text(_, 0)).mkString, "abcxefg")
    assertEquals((0 until 7).map(c.attr(_, 0).fg).mkString(","), "31,31,31,,31,31,31")
  }

  test("a top bigger than the base is cut to it, regions included") {
    val v = overlay(Text("ab"), layout(button("wide", Inc), "more"))
    assertEquals(v.render.replaceAll("\u001b\\[[0-9;]*m", ""), " w")
    assertEquals(v.clickAt(0, 1), Some(Inc))
    assertEquals(v.clickAt(0, 2), None)
  }

  test("an overlay takes its size from the base, filling as it fills") {
    val v = layout(Text("head"), overlay(box()(Text("x")).fill, Text("pop")), Text("foot"))
    assertEquals(
      v.renderIn(9, 6).split('\n').toList,
      List("head", "┌───────┐", "│ xpop  │", "│       │", "└───────┘", "foot")
    )
  }

  test("an overlay's focusables come after the base's in Tab order") {
    val v = overlay(row(pane("a", Inc), pane("b", Dec)), pane("pop", Wheel(1)))
    assertEquals(v.focusOrder, List("a", "b", "pop"))
    assertEquals(v.pressKey(Key.Up, "pop"), Some(Wheel(1)))
  }
}
