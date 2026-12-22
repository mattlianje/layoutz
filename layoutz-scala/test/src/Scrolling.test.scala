package layoutz

object ScrollingSpecs {
  sealed trait Msg
  final case class Moved(to: Viewport) extends Msg
  final case class Picked(n: Int) extends Msg
  final case class Wrapped(m: Msg) extends Msg
  final case class Chose(list: SelectList[String]) extends Msg
  final case class Took(item: String) extends Msg
  case object Inner extends Msg
  case object Other extends Msg
}

class ScrollingSpecs extends munit.FunSuite {
  import ScrollingSpecs._

  private def lines(s: String) = s.split("\n", -1).toList

  private val log: Seq[Element] = (1 to 10).map(i => Text(s"line $i"))

  /* ---- viewport ---- */

  private def logView(at: Viewport, height: Int): View[Msg] =
    viewport(at, Moved(_))(log: _*).fixedHeight(height)

  test("a viewport shows its height of the content, with a scrollbar") {
    assertEquals(
      lines(logView(Viewport.Top, 4).render),
      List("line 1 █", "line 2 │", "line 3 │", "line 4 │")
    )
    assertEquals(
      lines(logView(Viewport(3), 4).render),
      List("line 4 │", "line 5 █", "line 6 │", "line 7 │")
    )
  }

  test("Viewport.Bottom shows the end, wherever it is") {
    assertEquals(
      lines(logView(Viewport.Bottom, 3).render),
      List("line 8 │", "line 9 │", "line 10█")
    )
  }

  test("a viewport with room to spare shows everything, no scrollbar") {
    assertEquals(
      lines(viewport(Viewport.Top, Moved(_))(Text("a"), Text("b")).fixedHeight(4).render),
      List("a", "b", "", "")
    )
  }

  test("under fill the scrollbar goes on the right edge and the width is cut for it") {
    assertEquals(
      lines(
        viewport(Viewport.Top, Moved(_))(Text("a long line"), Text("b"), Text("c")).fill.renderIn(
          6,
          2
        )
      ),
      List("a lon█", "b    │")
    )
  }

  test("the wheel moves a viewport three rows a notch, sticking at the end") {
    val v = logView(Viewport.Top, 4)
    assertEquals(v.scrollAt(1, 0, 0), Some(Moved(Viewport(3))))
    assertEquals(v.scrollAt(-1, 0, 0), Some(Moved(Viewport.Top)))
    /* 10 lines in 4: row 6 is the end */
    assertEquals(logView(Viewport(4), 4).scrollAt(1, 0, 0), Some(Moved(Viewport.Bottom)))
    assertEquals(logView(Viewport.Bottom, 4).scrollAt(-1, 0, 0), Some(Moved(Viewport(3))))
  }

  test("keys move a viewport") {
    val v = logView(Viewport(2), 4)
    assertEquals(v.pressKey(Key.Down), Some(Moved(Viewport(3))))
    assertEquals(v.pressKey(Key.Up), Some(Moved(Viewport(1))))
    assertEquals(v.pressKey(Key.PageDown), Some(Moved(Viewport.Bottom)))
    assertEquals(v.pressKey(Key.PageUp), Some(Moved(Viewport.Top)))
    assertEquals(v.pressKey(Key.Home), Some(Moved(Viewport.Top)))
    assertEquals(v.pressKey(Key.End), Some(Moved(Viewport.Bottom)))
    assertEquals(v.pressKey(Key.Char('x')), None)
    /* up from the end goes from where the end is */
    assertEquals(logView(Viewport.Bottom, 4).pressKey(Key.Up), Some(Moved(Viewport(5))))
  }

  test("clicks inside a viewport reach the rows on show, and only those") {
    val items = (1 to 10).map(i => Text(s"item $i").onClick(Picked(i)))
    val v = viewport(Viewport(4), Moved(_))(items: _*).fixedHeight(3)
    assertEquals(v.clickAt(0, 1), Some(Picked(5)))
    assertEquals(v.clickAt(2, 1), Some(Picked(7)))
    assertEquals(v.clickAt(3, 1), None)
  }

  test("content that scrolls itself keeps the wheel; messages map through mapMsg") {
    val v =
      viewport(Viewport.Top, Moved(_))(Text("own").onScroll(_ => Inner), log(1), log(2)).fixedHeight(
        2
      )
    assertEquals(v.scrollAt(1, 0, 0), Some(Inner))
    assertEquals(v.scrollAt(1, 1, 0), Some(Moved(Viewport.Bottom)))
    assertEquals(
      logView(Viewport.Top, 4).mapMsg(Wrapped(_)).pressKey(Key.Down),
      Some(Wrapped(Moved(Viewport(1))))
    )
  }

  test("a viewport fills its share of a stack") {
    val v =
      layout(Text("Logs"), viewport(Viewport.Bottom, Moved(_))(log: _*).fill, Text("footer")).fill
    assertEquals(
      lines(v.renderIn(9, 5)),
      List("Logs     ", "line 8  │", "line 9  │", "line 10 █", "footer   ")
    )
  }

  /* ---- selectList ---- */

  private def fruits(list: SelectList[String]): View[Msg] =
    selectList(list, Chose(_), Took(_))(Text(_))

  private def stripped(s: String) = lines(s.replaceAll("\u001b\\[[0-9;]*m", ""))

  test("selectList draws a cursor") {
    assertEquals(stripped(fruits(SelectList(Seq("a", "b", "c"))).render), List("› a", "  b", "  c"))
  }

  test("selectList moves with keys, clicks and the wheel, and Enter picks") {
    val v = fruits(SelectList(Seq("a", "b", "c")))
    def at(m: Option[Msg]) = m.collect { case Chose(l) => l.index }
    assertEquals(at(v.pressKey(Key.Down)), Some(1))
    assertEquals(at(v.pressKey(Key.End)), Some(2))
    assertEquals(at(v.pressKey(Key.Up)), Some(0))
    assertEquals(at(v.clickAt(2, 1)), Some(2))
    assertEquals(at(v.scrollAt(1, 0, 0)), Some(1))
    assertEquals(v.pressKey(Key.Enter), Some(Took("a")))
    assertEquals(v.pressKey(Key.Char('x')), None)
  }

  test("an empty selectList moves nowhere and picks nothing") {
    val v = fruits(SelectList(Nil))
    assertEquals(v.pressKey(Key.Down), Some(Chose(SelectList(Nil))))
    assertEquals(v.pressKey(Key.Enter), None)
  }

  test("selectList keeps the cursor in sight") {
    val list = SelectList((1 to 6).map(_.toString), 4)
    assertEquals(list.selected, Some("5"))
    assertEquals(stripped(fruits(list).fill.renderIn(6, 2)), List("  4  █", "› 5  │"))
    assertEquals(stripped(fruits(list.moveTo(0)).fill.renderIn(6, 2)), List("› 1  █", "  2  │"))
    assertEquals(stripped(fruits(list.moveTo(9)).fill.renderIn(6, 2)), List("  5  │", "› 6  █"))
  }

  test("a focusable selectList takes keys only while focused") {
    val v = row(fruits(SelectList(Seq("a", "b"))).focusable("list"), Text("x").focusable("other"))
    assertEquals(v.pressKey(Key.Down, "list").collect { case Chose(l) => l.index }, Some(1))
    assertEquals(v.pressKey(Key.Down, "other"), None)
  }

  test("items can send their own messages") {
    val v: View[Msg] = selectList(SelectList(Seq("a")), Chose(_), Took(_))(x => button(x, Other))
    assertEquals(v.clickAt(0, 3), Some(Other))
  }
}
