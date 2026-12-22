package layoutz

/* A frame is a grid with one cell per terminal column. A wide character takes two cells (the
 * second is a Tail), and a combining mark goes in the cell before it
 *
 * Drawing a view only measures it. When the frame is shown, each view paints itself straight into
 * the grid, so no strings are built on the way... (except for the render and inline helpers)
 *
 * It's low-level and a bit gnarly on purpose (ints for chars, re-used pens heavy use of vars etc etc...) and runs
 * runs for every cell of every frame, so it avoids allocating */
private[layoutz] object Screen {

  private val BoldDim = (1 << 1) | (1 << 2)

  /* flags: SGR n at bit n, 1 bold to 9 strikethrough. fg/bg: "" for the default. extra: the
   * parameters it doesn't model, verbatim */
  final case class Attr(flags: Int, fg: String, bg: String, extra: String) {
    lazy val sgr: String = {
      val sb = new StringBuilder(Ansi.CSI).append('0')
      var n = 1
      while (n <= 9) {
        if ((flags & (1 << n)) != 0) sb.append(';').append(n)
        n += 1
      }
      if (fg.nonEmpty) sb.append(';').append(fg)
      if (bg.nonEmpty) sb.append(';').append(bg)
      if (extra.nonEmpty) sb.append(';').append(extra)
      sb.append('m').toString
    }

    /* What `render` writes: the style bits, then fg, then bg */
    lazy val textSgr: String = {
      val sb = new java.lang.StringBuilder
      val bits = (1 to 9).filter(n => (flags & (1 << n)) != 0)
      if (bits.nonEmpty) sb.append(Ansi.CSI).append(bits.mkString(";")).append('m')
      Seq(fg, bg, extra).foreach(p => if (p.nonEmpty) sb.append(Ansi.CSI).append(p).append('m'))
      sb.toString
    }
  }

  val Plain: Attr = Attr(0, "", "", "")

  /* One Attr per pen, so cells compare by reference. Bounded: a gradient makes a new one per
   * cell, and those are only ever compared by value */
  private val pens = new java.util.concurrent.ConcurrentHashMap[Attr, Attr]

  def pen(flags: Int, fg: String, bg: String, extra: String): Attr =
    if (flags == 0 && fg.isEmpty && bg.isEmpty && extra.isEmpty) Plain
    else {
      val a = Attr(flags, fg, bg, extra)
      val known = pens.get(a)
      if (known != null) known
      else if (pens.size >= 1024) a
      else {
        val raced = pens.putIfAbsent(a, a)
        if (raced == null) a else raced
      }
    }

  /* Pens set from Plain, shared the same way. Bounded: a gradient could set a new one per cell */
  private val fromPlain = new java.util.concurrent.ConcurrentHashMap[String, Attr]

  def penFor(pen: Attr, params: String): Attr =
    if (!(pen eq Plain)) applySgr(pen, params)
    else {
      val cached = fromPlain.get(params)
      if (cached != null) cached
      else {
        val a = applySgr(Plain, params)
        if (fromPlain.size < 256) fromPlain.putIfAbsent(params, a)
        a
      }
    }

  private def isDigits(s: String): Boolean = s.nonEmpty && s.forall(c => c >= '0' && c <= '9')

  def applySgr(pen: Attr, params: String): Attr = {
    if (params.isEmpty || params == "0") return Plain
    val ps = params.split(';')
    var flags = pen.flags
    var fg = pen.fg
    var bg = pen.bg
    var extra = pen.extra
    def keep(p: String): Unit = extra = if (extra.isEmpty) p else s"$extra;$p"
    var i = 0
    while (i < ps.length) {
      val p = ps(i)
      if (p.isEmpty || p == "0") { flags = 0; fg = ""; bg = ""; extra = "" }
      else if (isDigits(p)) {
        val n = Integer.parseInt(p)
        if (n >= 1 && n <= 9) flags |= 1 << n
        else if (n == 22) flags &= ~BoldDim
        else if (n == 23 || n == 24 || n == 27 || n == 28 || n == 29) flags &= ~(1 << (n - 20))
        else if (n == 25) flags &= ~((1 << 5) | (1 << 6))
        else if ((n >= 30 && n <= 37) || (n >= 90 && n <= 97)) fg = p
        else if (n == 39) fg = ""
        else if ((n >= 40 && n <= 47) || (n >= 100 && n <= 107)) bg = p
        else if (n == 49) bg = ""
        else if ((n == 38 || n == 48) && i + 2 < ps.length && ps(i + 1) == "5") {
          val v = s"$p;5;${ps(i + 2)}"
          if (n == 38) fg = v else bg = v
          i += 2
        } else if ((n == 38 || n == 48) && i + 4 < ps.length && ps(i + 1) == "2") {
          val v = s"$p;2;${ps(i + 2)};${ps(i + 3)};${ps(i + 4)}"
          if (n == 38) fg = v else bg = v
          i += 4
        } else keep(p)
      } else keep(p)
      i += 1
    }
    if (flags == pen.flags && fg == pen.fg && bg == pen.bg && extra == pen.extra) pen
    else Screen.pen(flags, fg, bg, extra)
  }

  /* What an outer colour or style does to a cell: sets what the cell doesn't set itself */
  def under(outer: Attr, a: Attr): Attr =
    if (outer eq Plain) a
    else if (a eq Plain) outer
    else
      pen(
        a.flags | outer.flags,
        if (a.fg.isEmpty) outer.fg else a.fg,
        if (a.bg.isEmpty) outer.bg else a.bg,
        if (a.extra.isEmpty) outer.extra else a.extra
      )

  /* ---- The grid ---- */

  /* The right half of a wide character: past the last code point */
  final val Tail = 0x110000

  /* A fresh grid is blank as it comes, with no filling: glyph 0 is a space, a null pen Plain */
  final class Canvas(val width: Int, val height: Int) {
    /* a code point, a Tail, 0 for a space, or -(n + 1) for clusters(n): a character and its
     * combining marks */
    private[Screen] val glyph = new Array[Int](width * height)
    private[Screen] val pen = new Array[Attr](width * height)
    private[Screen] val clusters = new java.util.ArrayList[String]
    /* each row is blank from here on */
    private[Screen] val ends = new Array[Int](height)
    /* painting is kept to rows top until bottom, and in each row to before width - cut(row) */
    private[Screen] var top = 0
    private[Screen] var bottom = height
    private val cut = new Array[Int](height)
    /* no wide character yet, so nothing to blank half of */
    private var wide = false

    /* Blank again, as fresh, for the next frame */
    def reset(): Unit = {
      var y = 0
      while (y < height) {
        val b = y * width
        java.util.Arrays.fill(glyph, b, b + ends(y), 0)
        java.util.Arrays.fill(pen.asInstanceOf[Array[AnyRef]], b, b + ends(y), null)
        ends(y) = 0
        y += 1
      }
      clusters.clear()
      wide = false
    }

    def text(x: Int, y: Int): String = textAt(y * width + x)
    def attr(x: Int, y: Int): Attr = penAt(y * width + x)
    def end(y: Int): Int = ends(y)

    private[Screen] def penAt(i: Int): Attr = { val a = pen(i); if (a == null) Plain else a }

    private[Screen] def glyphAt(i: Int): Int = { val g = glyph(i); if (g == 0) ' ' else g }

    private[Screen] def textAt(i: Int): String = {
      val g = glyphAt(i)
      if (g == Tail) "" else if (g < 0) clusters.get(-g - 1) else new String(Character.toChars(g))
    }

    private[Screen] def append(out: java.lang.StringBuilder, i: Int): Unit = {
      val g = glyphAt(i)
      if (g == Tail) ()
      else if (g < 0) out.append(clusters.get(-g - 1))
      else if (g >= 0x10000) out.append(Character.toChars(g))
      else out.append(g.toChar)
    }

    private def inside(x: Int, y: Int) = y >= top && y < bottom && x >= 0 && x < width - cut(y)

    private def set(i: Int, g: Int, a: Attr): Unit = { glyph(i) = g; pen(i) = a }

    /* Writing over half of a wide character blanks the other half */
    def put(x: Int, y: Int, g: Int, a: Attr): Unit =
      if (inside(x, y)) {
        val i = y * width + x
        if (wide) {
          if (glyph(i) == Tail && x > 0) set(i - 1, ' ', Plain)
          if (x + 1 < width && glyph(i + 1) == Tail) set(i + 1, ' ', Plain)
        }
        set(i, g, a)
        if (x >= ends(y)) ends(y) = x + 1
      }

    /* s(from until to), all printable ASCII, from x on */
    def putAscii(s: String, from: Int, to: Int, x: Int, y: Int, a: Attr): Unit =
      if (wide) {
        var k = from
        while (k < to) { put(x + k - from, y, s.charAt(k), a); k += 1 }
      } else if (y >= top && y < bottom) {
        val start = math.max(x, 0)
        val stop = math.min(x + to - from, width - cut(y))
        var c = start
        var i = y * width + start
        while (c < stop) {
          glyph(i) = s.charAt(from + c - x)
          pen(i) = a
          c += 1
          i += 1
        }
        if (stop > ends(y)) ends(y) = stop
      }

    /* cut in two by the edge, it's a space */
    def putWide(x: Int, y: Int, g: Int, a: Attr): Unit =
      if (inside(x, y)) {
        if (x + 1 >= width - cut(y)) put(x, y, ' ', Plain)
        else {
          put(x, y, g, a)
          wide = true
          val i = y * width + x + 1
          if (x + 2 < width && glyph(i + 1) == Tail) set(i + 1, ' ', Plain)
          set(i, Tail, a)
          if (x + 1 >= ends(y)) ends(y) = x + 2
        }
      }

    /* A one-row grid's cells, at x, y, under `outer` */
    def stamp(src: Canvas, x: Int, y: Int, outer: Attr): Unit = {
      var own: Attr = null
      var pen = outer
      var i = 0
      while (i < src.width) {
        val g = src.glyphAt(i)
        val a = src.penAt(i)
        if (!(a eq own)) { own = a; pen = under(outer, a) }
        if (i + 1 < src.width && src.glyph(i + 1) == Tail) { putWide(x + i, y, g, pen); i += 2 }
        else { if (g != Tail) put(x + i, y, g, pen); i += 1 }
      }
    }

    def join(x: Int, y: Int, mark: String): Unit =
      if (x > 0 && inside(x - 1, y)) {
        var i = y * width + x - 1
        if (glyph(i) == Tail && x > 1) i -= 1
        clusters.add(textAt(i) + mark)
        glyph(i) = -clusters.size
      }

    def blank(x: Int, y: Int, n: Int, a: Attr): Unit =
      if (wide || !(a eq Plain)) {
        var k = 0
        while (k < n) { put(x + k, y, ' ', a); k += 1 }
      } else if (y >= top && y < bottom && n > 0) {
        val start = math.max(x, 0)
        val stop = math.min(x + n, width - cut(y))
        if (stop > start) {
          val b = y * width
          java.util.Arrays.fill(glyph, b + start, b + stop, ' ')
          java.util.Arrays.fill(pen.asInstanceOf[Array[AnyRef]], b + start, b + stop, Plain)
          if (stop > ends(y)) ends(y) = stop
        }
      }

    /* Narrows rows y until y + n to end before `right(r)`; returns what to restore */
    private[Screen] def narrow(y: Int, n: Int, right: Int => Int): Array[Int] = {
      val saved = new Array[Int](n)
      var r = 0
      while (r < n) {
        val row = y + r
        if (row >= 0 && row < height) {
          saved(r) = cut(row)
          cut(row) = math.max(cut(row), width - right(r))
        }
        r += 1
      }
      saved
    }

    private[Screen] def restore(y: Int, saved: Array[Int]): Unit = {
      var r = 0
      while (r < saved.length) {
        if (y + r >= 0 && y + r < height) cut(y + r) = saved(r)
        r += 1
      }
    }
  }

  /* ---- Text ---- */

  /* How a drawn view paints itself at x, y, each cell under `outer` */
  abstract class Art {
    def paint(c: Canvas, x: Int, y: Int, outer: Attr): Unit
  }

  final class TextArt(s: String) extends Art {
    def paint(c: Canvas, x: Int, y: Int, outer: Attr): Unit = walk(s, c, x, y, outer, null, null)

    /* Its first line read once, for a piece laid many times; null when marks join its cells.
     * Pieces are shared between threads */
    @volatile private var line: Canvas = null

    def firstLine(width: Int): Canvas = {
      if (line == null) {
        val c = new Canvas(width, 1)
        walk(s, c, 0, 0, Plain, null, null)
        line = c
      }
      if (line.clusters.isEmpty) line else null
    }
  }

  def lineCount(s: String): Int = {
    var n = 1
    var i = s.indexOf('\n')
    while (i >= 0) { n += 1; i = s.indexOf('\n', i + 1) }
    n
  }

  /* Measures each line of `s`: its width, and where its last non-space cell ends. Returns its
   * kitty uploads. Given a canvas, it paints `s` there instead. Widths match realLength, so the
   * grid agrees with the layout */
  def walk(
      s: String,
      c: Canvas,
      x0: Int,
      y0: Int,
      outer: Attr,
      widths: Array[Int],
      inks: Array[Int]
  ): String = {
    var uploads: java.lang.StringBuilder = null
    val n = s.length
    var y = 0
    var x = 0
    var ink = 0
    var own = Plain
    var pen = outer
    var i = 0
    while (i < n) {
      val ch = s.charAt(i)
      if (ch >= ' ' && ch < 127) {
        var j = i + 1
        while (j < n && { val d = s.charAt(j); d >= ' ' && d < 127 }) j += 1
        if (c != null) c.putAscii(s, i, j, x0 + x, y0 + y, pen)
        if (!(own eq Plain)) ink = x + j - i
        else {
          var k = j - 1
          while (k >= i && s.charAt(k) == ' ') k -= 1
          if (k >= i) ink = x + k - i + 1
        }
        x += j - i
        i = j
      } else if (ch == '\n') {
        if (c == null) { widths(y) = x; inks(y) = ink }
        y += 1; x = 0; ink = 0; i += 1
      } else if (ch == '\u001b' && i + 1 < n) {
        val end = Ansi.escapeEnd(s, i)
        s.charAt(i + 1) match {
          case '[' if s.charAt(end - 1) == 'm' =>
            own = penFor(own, s.substring(i + 2, end - 1))
            pen = under(outer, own)
          case '_' if c == null => /* kitty graphics */
            if (uploads == null) uploads = new java.lang.StringBuilder
            uploads.append(s, i, end)
          case _ => ()
        }
        i = end
      } else {
        val pair = i + 1 < n && Character.isSurrogatePair(ch, s.charAt(i + 1))
        val cp = if (pair) Character.toCodePoint(ch, s.charAt(i + 1)) else ch.toInt
        val cn = if (pair) 2 else 1
        /* tabs and strays: one column, as measured */
        if (cp < 32 || cp == 127) {
          if (c != null) c.put(x0 + x, y0 + y, ' ', pen)
          x += 1
          if (!(own eq Plain)) ink = x
        } else
          codePointWidth(cp) match {
            case 0 => if (c != null) c.join(x0 + x, y0 + y, s.substring(i, i + cn))
            case 2 =>
              if (c != null) c.putWide(x0 + x, y0 + y, cp, pen)
              x += 2; ink = x
            case _ =>
              if (c != null) c.put(x0 + x, y0 + y, cp, pen)
              x += 1; ink = x
          }
        i += cn
      }
    }
    if (c == null) { widths(y) = x; inks(y) = ink }
    if (uploads == null) "" else uploads.toString
  }

  /* The pen switched only where it changes, reset at the end */
  private def appendLine(c: Canvas, y: Int, width: Int, out: java.lang.StringBuilder): Unit = {
    var pen = Plain
    var x = 0
    while (x < width) {
      val i = y * c.width + x
      val a = c.penAt(i)
      if (!((a eq pen) || a == pen)) {
        if (!(pen eq Plain)) out.append(Ansi.RESET)
        out.append(a.textSgr)
        pen = a
      }
      c.append(out, i)
      x += 1
    }
    if (!(pen eq Plain)) out.append(Ansi.RESET)
  }

  /* What `render` gives: the uploads, then each line as long as measured */
  def write(d: Drawn[_]): String = {
    val c = new Canvas(d.width, d.height)
    d.art.paint(c, 0, 0, Plain)
    val out = new java.lang.StringBuilder(d.uploads)
    var y = 0
    while (y < d.height) {
      if (y > 0) out.append('\n')
      appendLine(c, y, d.widths(y), out)
      y += 1
    }
    out.toString
  }

  /* ---- Containers ---- */

  /* Borders and the like come up on every draw: measured once. Bounded, as titles can change */
  private val pieces = new java.util.concurrent.ConcurrentHashMap[String, Drawn[Nothing]]

  def piece(s: String): Drawn[Nothing] = {
    val known = pieces.get(s)
    if (known != null) known
    else {
      val d = Drawn[Nothing](s)
      if (pieces.size < 256) pieces.putIfAbsent(s, d)
      d
    }
  }

  /* Where a container puts its children, border pieces and blanks. They're painted in order, so
   * later ones cover earlier ones, and nothing goes past the lines it measured */
  final class Sketch(rows: Int) extends Art {
    private val widths = new Array[Int](rows)
    private val inks = new Array[Int](rows)
    private val ops = new java.util.ArrayList[Op](math.max(8, rows))
    private var uploads = ""

    private def reach(r: Int, width: Int, ink: Int): Unit =
      if (r >= 0 && r < rows) {
        if (width > widths(r)) widths(r) = width
        if (ink > inks(r)) inks(r) = ink
      }

    /* d's lines from `from`, `count` of them, at x, y, cut `clip` columns in, under `pen`. The
     * first `padRows` rows are then padded out to `padTo` */
    def place(
        d: Drawn[_],
        x: Int,
        y: Int,
        from: Int = 0,
        count: Int = Int.MaxValue,
        padTo: Int = 0,
        padRows: Int = 0,
        clip: Int = Int.MaxValue,
        pen: Attr = Plain
    ): Sketch = {
      val n = math.min(count, d.height - from)
      var i = 0
      while (i < math.max(n, padRows)) {
        val len = if (i < n) math.min(d.widths(from + i), clip) else 0
        val ink =
          if (i >= n || len == 0) 0
          else if (pen eq Plain) math.min(d.inks(from + i), clip)
          else len
        val width = if (i < padRows) math.max(len, padTo) else len
        reach(y + i, x + width, if (ink > 0) x + ink else 0)
        i += 1
      }
      ops.add(new Place(d, x, y, from, n, padTo, padRows, clip, pen))
      if (d.uploads.nonEmpty) uploads += d.uploads
      this
    }

    /* d's first line `across` times side by side, on each of `down` rows */
    def tile(
        d: Drawn[_],
        x: Int,
        y: Int,
        across: Int = 1,
        down: Int = 1,
        pen: Attr = Plain
    ): Sketch = {
      val w = if (d.height > 0) d.widths(0) else 0
      if (across > 0 && w > 0) {
        val ink =
          if (!(pen eq Plain)) across * w
          else if (d.inks(0) > 0) (across - 1) * w + d.inks(0)
          else 0
        (0 until down).foreach(r => reach(y + r, x + across * w, if (ink > 0) x + ink else 0))
        ops.add(new Tile(d, x, y, across, down, pen))
      }
      this
    }

    def text(s: String, x: Int, y: Int, down: Int = 1, pen: Attr = Plain): Sketch =
      tile(piece(s), x, y, down = down, pen = pen)

    def blank(x: Int, y: Int, w: Int, h: Int = 1): Sketch = {
      if (w > 0) {
        (0 until h).foreach(r => reach(y + r, x + w, 0))
        ops.add(new Blank(x, y, w, h))
      }
      this
    }

    /* Each line ends at its last cell that isn't a plain space */
    def trim(): Sketch = { System.arraycopy(inks, 0, widths, 0, rows); this }

    def done[M](hits: List[(Rect, Handlers[M])]): Drawn[M] =
      new Drawn(widths, inks, hits, uploads, this, null)

    def paint(c: Canvas, x0: Int, y0: Int, outer: Attr): Unit = {
      val saved = c.narrow(y0, rows, r => x0 + widths(r))
      var k = 0
      while (k < ops.size) {
        ops.get(k).paint(c, x0, y0, outer)
        k += 1
      }
      c.restore(y0, saved)
    }
  }

  /* One thing a sketch lays out, painted relative to the sketch at x0, y0 */
  abstract private class Op {
    def paint(c: Canvas, x0: Int, y0: Int, outer: Attr): Unit
  }

  final private class Place(
      d: Drawn[_],
      x: Int,
      y: Int,
      from: Int,
      count: Int,
      padTo: Int,
      padRows: Int,
      clip: Int,
      pen: Attr
  ) extends Op {
    def paint(c: Canvas, x0: Int, y0: Int, outer: Attr): Unit = {
      val top = c.top
      val bottom = c.bottom
      if (from > 0 || count < d.height) {
        c.top = math.max(top, y0 + y)
        c.bottom = math.min(bottom, y0 + y + count)
      }
      val saved = if (clip < d.width) c.narrow(y0 + y, count, _ => x0 + x + clip) else null
      d.art.paint(c, x0 + x, y0 + y - from, under(outer, pen))
      if (saved != null) c.restore(y0 + y, saved)
      c.top = top
      c.bottom = bottom
      var r = 0
      while (r < padRows) {
        val len = if (r < count) math.min(d.widths(from + r), clip) else 0
        c.blank(x0 + x + len, y0 + y + r, padTo - len, outer)
        r += 1
      }
    }
  }

  final private class Tile(d: Drawn[_], x: Int, y: Int, across: Int, down: Int, pen: Attr)
      extends Op {
    def paint(c: Canvas, x0: Int, y0: Int, outer: Attr): Unit = {
      val p = under(outer, pen)
      val w = d.widths(0)
      val line = d.art match {
        case t: TextArt => t.firstLine(w)
        case _          => null
      }
      var r = 0
      while (r < down) {
        var k = 0
        while (k < across) {
          if (line != null) c.stamp(line, x0 + x + k * w, y0 + y + r, p)
          else d.art.paint(c, x0 + x + k * w, y0 + y + r, p)
          k += 1
        }
        r += 1
      }
    }
  }

  final private class Blank(x: Int, y: Int, w: Int, h: Int) extends Op {
    def paint(c: Canvas, x0: Int, y0: Int, outer: Attr): Unit =
      (0 until h).foreach(r => c.blank(x0 + x, y0 + y + r, w, outer))
  }

  /* ---- Showing ---- */

  /* d placed `indent` columns in, on a screen `cols` by `rows`, 0 for as big as it needs. Into
   * `reuse` when that is the right size, so a frame costs no new grid */
  def frame(d: Drawn[_], indent: Int, rows: Int, cols: Int, reuse: Canvas = null): Canvas = {
    val (w, h) = (if (cols > 0) cols else indent + d.width, if (rows > 0) rows else d.height)
    val c =
      if (reuse != null && reuse.width == w && reuse.height == h) { reuse.reset(); reuse }
      else new Canvas(w, h)
    d.art.paint(c, indent, 0, Plain)
    c
  }

  /* A cursor move costs about as much as rewriting this many unchanged cells */
  private val MaxGap = 5

  /* What turns a screen showing `old` (null: a blank one) into one showing `now`. Assumes the pen
   * starts Plain, and leaves it so. Returns whether it wrote anything. */
  def diff(old: Canvas, now: Canvas, out: java.lang.StringBuilder): Boolean = {
    val start = out.length
    var pen = Plain
    val oldRows = if (old == null) 0 else old.height
    val rowCount = math.max(oldRows, now.height)

    def goto(row: Int, col: Int): Unit =
      out.append(Ansi.CSI).append(row + 1).append(';').append(col + 1).append('H')

    var y = 0
    while (y < rowCount) {
      val oLen = if (y < oldRows) old.ends(y) else 0
      val nLen = if (y < now.height) now.ends(y) else 0
      val common = math.min(oLen, nLen)
      val ob = if (y < oldRows) y * old.width else 0
      val nb = y * now.width

      def same(x: Int) = {
        val og = old.glyphAt(ob + x)
        val ng = now.glyphAt(nb + x)
        (if (og >= 0) og == ng else ng < 0 && old.textAt(ob + x) == now.textAt(nb + x)) && {
          val oa = old.penAt(ob + x)
          val na = now.penAt(nb + x)
          (oa eq na) || oa == na
        }
      }

      /* Never start on the right half of a wide character, or on a kitty placeholder that takes
       * its image position from the cell before it; finish a wide character the run ends on */
      def flush(from0: Int, to0: Int): Unit = {
        var from = from0
        while (
          from > 0 && {
            val g = now.glyphAt(nb + from); g == Tail || g == Unicode.KITTY_PLACEHOLDER
          }
        ) from -= 1
        val to = if (to0 + 1 < nLen && now.glyphAt(nb + to0 + 1) == Tail) to0 + 1 else to0
        goto(y, from)
        var x = from
        while (x <= to) {
          val a = now.penAt(nb + x)
          if (!((a eq pen) || a == pen)) { out.append(a.sgr); pen = a }
          now.append(out, nb + x)
          x += 1
        }
      }

      /* runs of changed columns, merging short unchanged gaps */
      var x = 0
      var runStart = -1
      var runEnd = -1
      while (x < nLen) {
        if (x >= common || !same(x)) {
          if (runStart >= 0 && x - runEnd - 1 <= MaxGap) runEnd = x
          else {
            if (runStart >= 0) flush(runStart, runEnd)
            runStart = x; runEnd = x
          }
        }
        x += 1
      }
      if (runStart >= 0) flush(runStart, runEnd)

      if (nLen < oLen) {
        goto(y, nLen)
        if (pen != Plain) { out.append(Plain.sgr); pen = Plain }
        out.append(Ansi.CSI).append('K')
      }
      y += 1
    }
    if (pen != Plain) out.append(Plain.sgr)
    out.length > start
  }
}
