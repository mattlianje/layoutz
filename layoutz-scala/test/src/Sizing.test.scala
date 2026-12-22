package layoutz

object SizingSpecs {
  sealed trait Msg
  case object Inner extends Msg
  case object Outer extends Msg
}

class SizingSpecs extends munit.FunSuite {
  import SizingSpecs._

  private def lines(s: String) = s.split("\n", -1).toList

  /* ---- fill ---- */

  test("with no room, fill and sized views draw at their natural size") {
    assertEquals(box()(Text("x")).fill.render, box()(Text("x")).render)
    assertEquals(row(Text("a"), Text("b").fill).render, "a b")
    assertEquals(sized((w, h) => Text(s"$w x $h")).render, "80 x 24")
  }

  test("a filled box takes the whole room") {
    assertEquals(
      lines(box("t")(Text("x")).fill.renderIn(10, 4)),
      List("┌───t────┐", "│ x      │", "│        │", "└────────┘")
    )
  }

  test("fill children share what a row leaves, the odd column going to the first") {
    assertEquals(
      lines(row(box()(Text("x")).fill, box()(Text("y")).fill).fill.renderIn(30, 3)),
      List(
        "┌─────────────┐ ┌────────────┐",
        "│ x           │ │ y          │",
        "└─────────────┘ └────────────┘"
      )
    )
  }

  test("a sidebar fixed in width fills down, written either way round") {
    val expected = List(
      "┌──nav──┐ ┌───────main────────┐",
      "│ a     │ │ hello             │",
      "│       │ │                   │",
      "└───────┘ └───────────────────┘"
    )
    val main = box("main")(Text("hello")).fill
    assertEquals(
      lines(row(box("nav")(Text("a")).fixedWidth(9).fill, main).fill.renderIn(31, 4)),
      expected
    )
    assertEquals(
      lines(row(box("nav")(Text("a")).fill.fixedWidth(9), main).fill.renderIn(31, 4)),
      expected
    )
  }

  test("fill children share what a stack leaves, pushing the rest down") {
    assertEquals(
      lines(layout(Text("top"), Text("mid").fill, Text("footer")).fill.renderIn(10, 5)),
      List("top       ", "mid       ", "          ", "          ", "footer    ")
    )
  }

  test("fillWidth stretches across without taking height; plain children keep their size") {
    assertEquals(
      lines(layout(box()(Text("Title")).fillWidth, Text("body"), hr.fillWidth).fill.renderIn(
        12,
        6
      )),
      List(
        "┌──────────┐",
        "│ Title    │",
        "└──────────┘",
        "body        ",
        "────────────",
        "            "
      )
    )
  }

  test("fillHeight stretches down and keeps its width") {
    assertEquals(
      lines(row(vr(1).fillHeight, Text("x")).fill.renderIn(5, 3)),
      List("│ x  ", "│    ", "│    ")
    )
  }

  test("sections and padding pass the room on to a filling child") {
    assertEquals(
      lines(section("S")(box()(Text("x")).fill).fill.renderIn(9, 4)),
      List("=== S ===", "┌───────┐", "│ x     │", "└───────┘")
    )
    assertEquals(
      lines(pad(1)(box()(Text("p")).fill).fill.renderIn(8, 5)),
      List("        ", " ┌────┐ ", " │ p  │ ", " └────┘ ", "        ")
    )
  }

  test("auto-centred children centre in the width a stack fills") {
    assertEquals(
      lines(layout(Text("ab").center(), Text("wide")).fillWidth.renderIn(10, 3)),
      List("    ab    ", "wide      ")
    )
  }

  test("a border can be set after fill") {
    assertEquals(
      lines(box()(Text("b")).fill.border(Border.Double).renderIn(7, 3)),
      List("╔═════╗", "║ b   ║", "╚═════╝")
    )
  }

  test("a filled box keeps its border whole: its title and content are cut to fit") {
    assertEquals(
      lines(box("Pick one of 100")(Text("x")).fill.renderIn(12, 3)),
      List("┌──Pick …──┐", "│ x        │", "└──────────┘")
    )
    assertEquals(
      lines(box()(Text("a"), Text("b"), Text("long")).fill.renderIn(6, 4)),
      List("┌────┐", "│ a  │", "│ b  │", "└────┘")
    )
  }

  test("a fill takes its room and no more: what doesn't fit doesn't push its neighbours") {
    assertEquals(
      lines(layout(layout(Text("1"), Text("2"), Text("3")).fill, Text("end")).fill.renderIn(3, 3)),
      List("1  ", "2  ", "end")
    )
  }

  /* ---- fixed ---- */

  test("fixed sizes stretch to and cut at their size, and combine") {
    assertEquals(lines(Text("x").fixedWidth(3).fixedHeight(2).render), List("x  ", "   "))
    assertEquals(Text("abcdef").fixedWidth(3).render, "abc")
    assertEquals(
      lines(layout(Text("a"), Text("b"), Text("c")).fixedHeight(2).render),
      List("a", "b")
    )
    assertEquals(
      box()(Text("x")).fixedWidth(8).fixedHeight(3).render,
      box()(Text("x")).fill.renderIn(8, 3)
    )
  }

  test("cutting keeps escape codes and halves no wide character") {
    assertEquals(
      Text("abcdef").color(Color.Red).fixedWidth(2).render,
      "\u001b[31mab\u001b[0m"
    )
    assertEquals(Text("漢字漢字").fixedWidth(3).render, "漢 ")
  }

  /* ---- sized ---- */

  test("sized builds from the room it gets") {
    assertEquals(
      lines(box()(sized((w, h) => Text(s"$w x $h")).fill).fill.renderIn(14, 4)),
      List("┌────────────┐", "│ 10 x 2     │", "│            │", "└────────────┘")
    )
  }

  /* ---- hits ---- */

  test("a handler around a fill answers all over the room it took") {
    val v = box()(Text("x")).fill.onClick(Outer)
    assertEquals(v.draw(Room(10, 5)).clickAt(4, 9), Some(Outer))
    assertEquals(v.draw(Room(10, 5)).clickAt(5, 9), None)
  }

  test("handlers land where the shared room puts their element") {
    val v = row(box()(Text("x")).fill, box()(button("ok", Inner)).fill).fill
    /* the second box starts at column 16 of 30, its button 2 in */
    assertEquals(v.draw(Room(30, 3)).clickAt(1, 18), Some(Inner))
    assertEquals(v.draw(Room(30, 3)).clickAt(1, 17), None)
    assertEquals(v.draw(Room(30, 3)).clickAt(1, 3), None)
  }

  test("cutting cuts the handlers too") {
    val v = button("abcdef", Inner).fixedWidth(3)
    assertEquals(v.clickAt(0, 2), Some(Inner))
    assertEquals(v.clickAt(0, 4), None)
  }

  /* ---- cells and text ---- */

  test("a container paints the cells its text reads back as, its lines as long as measured") {
    val wide = "日本語"
    val views: Seq[Element] = Seq(
      box(s"T $wide")(Text("a"), Text(s"$wide x")),
      box("a very long title")(Text("x")).fixedWidth(8),
      box()(Text("x")).border(Border.Custom("++", "=", "||")),
      box("t")(Text("x")).fill,
      table(Seq(Text("id"), Text(wide)), Seq(Seq(Text("1"), Text("a\nbb\nccc")), Seq(Text(wide)))),
      table(Seq(Text("a")), Seq(Seq(Text("x")))).border(Border.Double),
      row(Text("a\n\n"), box()(Text("b")), Text(s"$wide  ")),
      row(box()(Text("x")).color(Color.Green), Text("y").style(Style.Bold)).gap(3),
      layout(Text("x").color(Color.Red), row(Text("a"), Text("b")).colorBg(Color.Blue)),
      layout(Text("a\n\n"), Text(""), Text("\n"), box()(Text(wide)))
    )
    views.foreach { v =>
      val d = v.draw(Room(30, 10))
      def cells(d: Drawn[_]) = {
        val c = Screen.frame(d, 0, 0, 0)
        (0 until c.height).map(y => (0 until c.width).map(x => (c.text(x, y), c.attr(x, y))))
      }
      assertEquals(cells(Drawn[Nothing](d.text)), cells(d), d.text)
      assertEquals(d.text.split("\n", -1).map(realLength).toList, d.widths.toList)
    }
  }
}
