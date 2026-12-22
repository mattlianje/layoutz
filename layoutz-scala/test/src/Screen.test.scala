package layoutz

import scala.collection.mutable

/* Just enough of a terminal to replay what Screen.diff writes */
final class Emulator {
  private val grid = mutable.Map.empty[(Int, Int), (String, Screen.Attr)]
  private var row = 0
  private var col = 0
  private var pen = Screen.Plain

  /* Writing over either half of a wide character erases all of it */
  private def erase(r: Int, c: Int): Unit = grid.get((r, c)).foreach { case (t, _) =>
    if (t.isEmpty) grid.remove((r, c - 1))
    else if (grid.get((r, c + 1)).exists(_._1.isEmpty)) grid.remove((r, c + 1))
    grid.remove((r, c))
  }

  def feed(s: String): Unit = {
    var i = 0
    while (i < s.length) {
      val ch = s.charAt(i)
      if (ch == '\u001b' && s.charAt(i + 1) == '[') {
        var j = i + 2
        while (s.charAt(j) < '@' || s.charAt(j) > '~') j += 1
        val params = s.substring(i + 2, j)
        s.charAt(j) match {
          case 'H' =>
            val p = params.split(';')
            row = p(0).toInt - 1; col = p(1).toInt - 1
          case 'm' => pen = Screen.applySgr(pen, params)
          case 'K' =>
            grid.keys.filter { case (r, c) => r == row && c >= col }.toList.foreach(grid.remove)
          case 'J' if params == "2" => grid.clear()
          case _                    => ()
        }
        i = j + 1
      } else {
        val cp = s.codePointAt(i)
        val t = new String(Character.toChars(cp))
        codePointWidth(cp) match {
          case 0 =>
            val (pt, pa) = grid((row, col - 1)); grid((row, col - 1)) = (pt + t, pa)
          case 2 =>
            erase(row, col); erase(row, col + 1)
            grid((row, col)) = (t, pen); grid((row, col + 1)) = ("", pen); col += 2
          case _ =>
            erase(row, col); grid((row, col)) = (t, pen); col += 1
        }
        i += Character.charCount(cp)
      }
    }
  }

  /* A plain space and an untouched cell look the same */
  private def visible(m: collection.Map[(Int, Int), (String, Screen.Attr)]) =
    m.filterNot { case (_, (t, a)) => t == " " && a == Screen.Plain }.toMap

  def shows: Map[(Int, Int), (String, Screen.Attr)] = visible(grid)
}

object Emulator {
  def cells(c: Screen.Canvas): Map[(Int, Int), (String, Screen.Attr)] = {
    val m = mutable.Map.empty[(Int, Int), (String, Screen.Attr)]
    for (y <- 0 until c.height; x <- 0 until c.end(y)) m((y, x)) = (c.text(x, y), c.attr(x, y))
    m.filterNot { case (_, (t, a)) => t == " " && a == Screen.Plain }.toMap
  }
}

class ScreenSpecs extends munit.FunSuite {
  import Screen._

  private def diffText(old: Canvas, now: Canvas): String = {
    val sb = new java.lang.StringBuilder
    diff(old, now, sb)
    sb.toString
  }

  private def grid(text: String, indent: Int = 0, rows: Int = 0, cols: Int = 0): Canvas =
    frame(Drawn[Nothing](text), indent, rows, cols)

  private def row(c: Canvas, y: Int): List[String] = (0 until c.end(y)).map(c.text(_, y)).toList

  test("text into cells: widths match realLength, wide chars take two cells") {
    val text = "a漢b\néx\u001b[31mred\u001b[0m"
    val c = grid(text)
    assertEquals(c.height, 2)
    assertEquals(row(c, 0), List("a", "漢", "", "b"))
    assertEquals(row(c, 1), List("é", "x", "r", "e", "d"))
    assertEquals(c.attr(2, 1), Attr(0, "31", "", ""))
    assertEquals(c.end(0), realLength("a漢b"))
    assertEquals(Drawn[Nothing](text).widths.toList, List(4, 5))
  }

  test("SGR state") {
    val p = applySgr(Plain, "1;38;5;200;48;2;1;2;3")
    assertEquals(p, Attr(1 << 1, "38;5;200", "48;2;1;2;3", ""))
    assertEquals(applySgr(p, "22;39"), Attr(0, "", "48;2;1;2;3", ""))
    assertEquals(applySgr(p, "0"), Plain)
    assertEquals(applySgr(p, ""), Plain)
    assertEquals(p.sgr, "\u001b[0;1;38;5;200;48;2;1;2;3m")
  }

  test("kitty uploads are lifted out of the grid") {
    val img = KittyImage(Array[Byte](1, 2, 3), KittyProtocol.FORMAT_RGB, 2, 1, 1, 1)
    val d = Drawn[Nothing](s"x${img.render}y")
    assert(d.uploads.startsWith("\u001b_G"))
    assertEquals(d.height, 1)
    assertEquals(d.width, 4) // x, two placeholders, y
  }

  test("an unchanged frame writes nothing") {
    val text = box("t")("hello", "world").render
    assertEquals(diffText(grid(text), grid(text)), "")
  }

  test("one changed cell writes one move and one cell") {
    assertEquals(diffText(grid("count: 1\nfooter"), grid("count: 2\nfooter")), "\u001b[1;8H2")
  }

  test("shorter rows and vanished rows are cleared") {
    val a = grid("hello world\nsecond")
    val b = grid("hello")
    val emu = new Emulator
    emu.feed(diffText(null, a))
    emu.feed(diffText(a, b))
    assertEquals(emu.shows, Emulator.cells(b))
  }

  test("runs never start inside a wide character or on a bare kitty placeholder") {
    /* a kitty row: only its first placeholder carries row/column marks, the rest are inferred
     * from the cell before, so a change on a bare one is redrawn from the marked cell */
    val p = new String(Character.toChars(Unicode.KITTY_PLACEHOLDER))
    val marks = new String(Character.toChars(Unicode.ROW_COLUMN_DIACRITICS(0))) * 2
    val a = grid(s"\u001b[38;2;0;0;1m$p$marks$p$p")
    val b = grid(s"\u001b[38;2;0;0;1m$p$marks$p\u001b[38;2;0;0;2m$p")
    assert(diffText(a, b).startsWith("\u001b[1;1H"))

    val w1 = grid("漢字")
    val w2 = grid("漢x ") // right half of 字 replaced
    assert(diffText(w1, w2).startsWith("\u001b[1;3H"))
  }

  test("placing: indent and clip, wide chars cut at the edge become spaces") {
    val c = grid("ab漢\n\nxyz", indent = 2, rows = 2, cols = 5)
    assertEquals(c.height, 2)
    assertEquals(row(c, 0), List(" ", " ", "a", "b", " "))
    assertEquals(c.end(1), 0)
  }

  /* ---- replaying the diff always lands on the new frame ---- */

  private val rnd = new scala.util.Random(42)
  private val glyphs = Vector("a", "b", "x", " ", "-", "│", "█", "漢", "字", "🙂", "é")
  private val sgrs =
    Vector("31", "1;32", "38;5;200", "48;2;1;2;3", "0", "4", "22", "7", "39;49", "1;2;3")

  private def randomText(): String = {
    val rows = rnd.nextInt(8)
    (0 until rows).map { _ =>
      val sb = new StringBuilder
      (0 until rnd.nextInt(30)).foreach { _ =>
        if (rnd.nextInt(5) == 0) sb.append(s"\u001b[${sgrs(rnd.nextInt(sgrs.length))}m")
        sb.append(glyphs(rnd.nextInt(glyphs.length)))
      }
      sb.toString
    }.mkString("\n")
  }

  private def mutate(text: String): String =
    text.map(c => if (c.isLetter && rnd.nextInt(10) == 0) 'Z' else c) +
      (if (rnd.nextBoolean()) "" else "\n" + randomText())

  test("replayed diffs reproduce the new frame (randomized)") {
    (0 until 3000).foreach { n =>
      val aText = randomText()
      val a = grid(aText)
      val b = grid(if (n % 2 == 0) randomText() else mutate(aText))
      val emu = new Emulator
      emu.feed(diffText(null, a))
      assertEquals(emu.shows, Emulator.cells(a), s"first frame, case $n")
      emu.feed(diffText(a, b))
      assertEquals(emu.shows, Emulator.cells(b), s"second frame, case $n")
    }
  }

  test("replayed diffs survive placing: indent changes and clipping (randomized)") {
    (0 until 1000).foreach { n =>
      val a = grid(randomText(), rnd.nextInt(4), 1 + rnd.nextInt(8), 1 + rnd.nextInt(40))
      val b = grid(randomText(), rnd.nextInt(4), 1 + rnd.nextInt(8), 1 + rnd.nextInt(40))
      val emu = new Emulator
      emu.feed(diffText(null, a))
      emu.feed(diffText(a, b))
      assertEquals(emu.shows, Emulator.cells(b), s"case $n")
    }
  }
}
