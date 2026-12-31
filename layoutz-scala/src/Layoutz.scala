package object layoutz {

  import scala.language.implicitConversions
  import scala.annotation.unchecked.uncheckedVariance

  type Width = Int
  type Height = Int
  type Padding = Int

  private object Dimensions {
    val MIN_CONTENT_PADDING = 2
    val BORDER_THICKNESS = 2
    val SIDE_PADDING = 2
    val PROGRESS_BAR_WIDTH = 20
    val TREE_INDENTATION = 4
    val TREE_CONNECTOR_SPACING = 3
    val DEFAULT_RULE_WIDTH = 50

    val DEFAULT_CHART_WIDTH = 40
    val CHART_LABEL_MAX_WIDTH = 15
    val CHART_LABEL_SPACING = 15

    val BOX_INNER_PADDING = 4 /* 2 a side */
    val BOX_BORDER_WIDTH = 2 /* left and right */
    val BOX_BORDER_HEIGHT = 2 /* top and bottom */

    val PRINTABLE_ASCII_START = 32
    val PRINTABLE_ASCII_END = 126
    val CTRL_CHAR_OFFSET = 64
  }

  private object Glyphs {
    val TOP_LEFT = "┌"; val TOP_RIGHT = "┐"; val BOTTOM_LEFT = "└";
    val BOTTOM_RIGHT = "┘"
    val HORIZONTAL = "─"; val VERTICAL = "│"; val CROSS = "┼"
    val TEE_DOWN = "┬"; val TEE_UP = "┴"; val TEE_RIGHT = "├";
    val TEE_LEFT = "┤"

    val BULLET = "•"; val SPACE = " "; val BAR_FILLED = "█"; val BAR_EMPTY = "─"
    val BULLET_STYLES = Array("•", "◦", "▪")

    val TREE_BRANCH = "├──"; val TREE_LAST_BRANCH = "└──";
    val TREE_VERTICAL = "│"
    val TREE_INDENT = " " * Dimensions.TREE_INDENTATION

    /* a space, then 1/8 to 8/8 of a cell from the bottom */
    val BLOCK_CHARS = Array(' ', '▁', '▂', '▃', '▄', '▅', '▆', '▇', '█')

    /*
     * Braille dot positions: each char is 2x4 dots
     * ┌───┬───┐
     * │ 1 │ 4 │  bits: 0x01, 0x08
     * │ 2 │ 5 │  bits: 0x02, 0x10
     * │ 3 │ 6 │  bits: 0x04, 0x20
     * │ 7 │ 8 │  bits: 0x40, 0x80
     * └───┴───┘
     */
    val BRAILLE_DOTS: Array[Array[Int]] = Array(
      Array(0x01, 0x08),
      Array(0x02, 0x10),
      Array(0x04, 0x20),
      Array(0x40, 0x80)
    )
  }

  private object Palette {
    val DEFAULT_COLORS: Array[Color] = Array(
      Color.Blue,
      Color.Green,
      Color.Red,
      Color.Yellow,
      Color.Magenta,
      Color.Cyan
    )
  }

  private[layoutz] object Ansi {
    val ESC = ""
    val CSI = ESC + "["
    val OSC = ESC + "]"
    val APC = ESC + "_"
    val ST = ESC + "\\"
    val BEL = ""

    def sgr(code: String): String = CSI + code + "m"

    /* Button press/release reports (1000) in SGR encoding (1006) */
    val MOUSE_ON: String = CSI + "?1000h" + CSI + "?1006h"
    val MOUSE_OFF: String = CSI + "?1006l" + CSI + "?1000l"

    /* Full-screen apps draw on the alternate screen, leaving the shell's screen and scrollback */
    val ALT_SCREEN_ON: String = CSI + "?1049h"
    val ALT_SCREEN_OFF: String = CSI + "?1049l"

    /* Synchronized output: the terminal shows a frame only once all of it has arrived */
    val SYNC_BEGIN: String = CSI + "?2026h"
    val SYNC_END: String = CSI + "?2026l"

    /* Ask for the screen size: park the cursor far past the corner and have it reported */
    val SIZE_PROBE: String = ESC + "7" + CSI + "999;999H" + CSI + "6n" + ESC + "8"

    val RESET = sgr("0")

    def wrap(code: String, content: String): String = sgr(code) + content + RESET

    val CURSOR_HOME = CSI + "H"

    def cursorUp(n: Int): String = CSI + n + "A\r"

    val CLEAR_TO_EOL = CSI + "K"

    def setTitle(t: String): String = OSC + "2;" + t + BEL

    /* A CSI ends at its final byte, an OSC, APC or DCS at its BEL or ST, anything else after one
     * character */
    def escapeEnd(s: String, i: Int): Int = {
      def stringEnd(j: Int) = s.startsWith(BEL, j) || s.startsWith(ST, j)
      s.charAt(i + 1) match {
        case '[' =>
          var j = i + 2
          while (j < s.length && (s.charAt(j) < '@' || s.charAt(j) > '~')) j += 1
          math.min(s.length, j + 1)
        case ']' | '_' | 'P' =>
          var j = i + 2
          while (j < s.length && !stringEnd(j)) j += 1
          if (j >= s.length) s.length else if (s.startsWith(BEL, j)) j + 1 else j + 2
        case _ => i + 2
      }
    }
  }

  private[layoutz] object Unicode {
    final val KITTY_PLACEHOLDER = 0x10eeee

    val ROW_COLUMN_DIACRITICS: Array[Int] = Array(
      0x0305, 0x030d, 0x030e, 0x0310, 0x0312, 0x033d, 0x033e, 0x033f, 0x0346,
      0x034a, 0x034b, 0x034c, 0x0350, 0x0351, 0x0352, 0x0357, 0x035b, 0x0363,
      0x0364, 0x0365, 0x0366, 0x0367, 0x0368, 0x0369, 0x036a, 0x036b, 0x036c,
      0x036d, 0x036e, 0x036f, 0x0483, 0x0484, 0x0485, 0x0486, 0x0487, 0x0592,
      0x0593, 0x0594, 0x0595, 0x0597, 0x0598, 0x0599, 0x059c, 0x059d, 0x059e,
      0x059f, 0x05a0, 0x05a1, 0x05a8, 0x05a9, 0x05ab, 0x05ac, 0x05af, 0x05c4,
      0x0610, 0x0611, 0x0612, 0x0613, 0x0614, 0x0615, 0x0616, 0x0617, 0x0657,
      0x0658, 0x0659, 0x065a, 0x065b, 0x065d, 0x065e, 0x06d6, 0x06d7, 0x06d8,
      0x06d9, 0x06da, 0x06db, 0x06dc, 0x06df, 0x06e0, 0x06e1, 0x06e2, 0x06e4,
      0x06e7, 0x06e8, 0x06eb, 0x06ec, 0x0730, 0x0732, 0x0733, 0x0735, 0x0736,
      0x073a, 0x073d, 0x073f, 0x0740, 0x0741, 0x0743, 0x0745, 0x0747, 0x0749,
      0x074a, 0x07eb, 0x07ec, 0x07ed, 0x07ee, 0x07ef, 0x07f0, 0x07f1, 0x07f3,
      0x0816, 0x0817, 0x0818, 0x0819, 0x081b, 0x081c, 0x081d, 0x081e, 0x081f,
      0x0820, 0x0821, 0x0822, 0x0823, 0x0825, 0x0826, 0x0827, 0x0829, 0x082a,
      0x082b, 0x082c, 0x082d, 0x0951, 0x0953, 0x0954, 0x0f82, 0x0f83, 0x0f86,
      0x0f87, 0x135d, 0x135e, 0x135f, 0x17dd, 0x193a, 0x1a17, 0x1a75, 0x1a76,
      0x1a77, 0x1a78, 0x1a79, 0x1a7a, 0x1a7b, 0x1a7c, 0x1b6b, 0x1b6d, 0x1b6e,
      0x1b6f, 0x1b70, 0x1b71, 0x1b72, 0x1b73, 0x1cd0, 0x1cd1, 0x1cd2, 0x1cda,
      0x1cdb, 0x1ce0, 0x1dc0, 0x1dc1, 0x1dc3, 0x1dc4, 0x1dc5, 0x1dc6, 0x1dc7,
      0x1dc8, 0x1dc9, 0x1dcb, 0x1dcc, 0x1dd1, 0x1dd2, 0x1dd3, 0x1dd4, 0x1dd5,
      0x1dd6, 0x1dd7, 0x1dd8, 0x1dd9, 0x1dda, 0x1ddb, 0x1ddc, 0x1ddd, 0x1dde,
      0x1ddf, 0x1de0, 0x1de1, 0x1de2, 0x1de3, 0x1de4, 0x1de5, 0x1de6, 0x1dfe,
      0x20d0, 0x20d1, 0x20d4, 0x20d5, 0x20d6, 0x20d7, 0x20db, 0x20dc, 0x20e1,
      0x20e7, 0x20e9, 0x20f0, 0x2cef, 0x2cf0, 0x2cf1, 0x2de0, 0x2de1, 0x2de2,
      0x2de3, 0x2de4, 0x2de5, 0x2de6, 0x2de7, 0x2de8, 0x2de9, 0x2dea, 0x2deb,
      0x2dec, 0x2ded, 0x2dee, 0x2def, 0x2df0, 0x2df1, 0x2df2, 0x2df3, 0x2df4,
      0x2df5, 0x2df6, 0x2df7, 0x2df8, 0x2df9, 0x2dfa, 0x2dfb, 0x2dfc, 0x2dfd,
      0x2dfe, 0x2dff, 0xa66f, 0xa67c, 0xa67d, 0xa6f0, 0xa6f1, 0xa8e0, 0xa8e1,
      0xa8e2, 0xa8e3, 0xa8e4, 0xa8e5, 0xa8e6, 0xa8e7, 0xa8e8, 0xa8e9, 0xa8ea,
      0xa8eb, 0xa8ec, 0xa8ed, 0xa8ee, 0xa8ef, 0xa8f0, 0xa8f1, 0xaab0, 0xaab2,
      0xaab3, 0xaab7, 0xaab8, 0xaabe, 0xaabf, 0xaac1, 0xfe20, 0xfe21, 0xfe22,
      0xfe23, 0xfe24, 0xfe25, 0xfe26, 0x10a0f, 0x10a38, 0x1d185, 0x1d186,
      0x1d187, 0x1d188, 0x1d189, 0x1d1aa, 0x1d1ab, 0x1d1ac, 0x1d1ad, 0x1d242,
      0x1d243, 0x1d244
    )

    /* A bit set, not a Set[Int]: no boxing on a lookup made for every wide-ish character */
    val ZERO_WIDTH: java.util.BitSet = {
      val bits = new java.util.BitSet
      ROW_COLUMN_DIACRITICS.foreach(bits.set)
      bits.set(0x200b, 0x200e) /* zero-width space, non-joiner, joiner */
      bits.set(0xfe00, EMOJI_SELECTOR) /* variation selectors */
      bits
    }

    /* Asks for the emoji form of the character before it, which is two cells wide */
    final val EMOJI_SELECTOR = 0xfe0f

    /* The emoji among the symbols below U+2CEF that are two cells wide on their own */
    val WIDE_SYMBOLS: java.util.BitSet = {
      val bits = new java.util.BitSet
      Seq(
        0x231a, 0x231b, 0x2329, 0x232a, 0x23e9, 0x23ea, 0x23eb, 0x23ec, 0x23f0, 0x23f3, 0x25fd,
        0x25fe, 0x2614, 0x2615, 0x267f, 0x2693, 0x26a1, 0x26aa, 0x26ab, 0x26bd, 0x26be, 0x26c4,
        0x26c5, 0x26ce, 0x26d4, 0x26ea, 0x26f2, 0x26f3, 0x26f5, 0x26fa, 0x26fd, 0x2705, 0x270a,
        0x270b, 0x2728, 0x274c, 0x274e, 0x2753, 0x2754, 0x2755, 0x2757, 0x2795, 0x2796, 0x2797,
        0x27b0, 0x27bf, 0x2b1b, 0x2b1c, 0x2b50, 0x2b55
      ).foreach(bits.set)
      bits.set(0x2648, 0x2654) /* zodiac */
      bits
    }

    final val ASCII_FAST_PATH_END = 0x0300
    val COMBINING_DIACRITICAL = (0x0300, 0x0370)
    val HANGUL_JAMO = (0x1100, 0x1200)
    val CJK_MAIN = (0x2e80, 0x9fff)
    val HANGUL_SYLLABLES = (0xac00, 0xd7a4)
    val CJK_COMPAT_IDEOGRAPHS = (0xf900, 0xfb00)
    val VERTICAL_FORMS = (0xfe10, 0xfe20)
    val CJK_COMPAT_FORMS = (0xfe30, 0xfe70)
    val FULLWIDTH_FORMS = (0xff00, 0xff61)
    val FULLWIDTH_SYMBOLS = (0xffe0, 0xffe7)
    final val EMOJI_START = 0x1f000
    val SUPPLEMENTARY_IDEOGRAPHS = (0x20000, 0x2ffff)
    val TERTIARY_IDEOGRAPHS = (0x30000, 0x3ffff)
  }

  private def textWidth(text: String): Int = {
    var widest = 0
    var start = 0
    while (start < text.length) {
      val nl = text.indexOf('\n', start)
      val end = if (nl < 0) text.length else nl
      widest = math.max(widest, realLength(text, start, end))
      start = end + 1
    }
    widest
  }

  /* String.split('\n') and split("\n", -1) without a regex, which Scala Native runs them through
   * at some 30x the cost */
  implicit private[layoutz] class Lines(private val text: String) extends AnyVal {
    def splitLines: Array[String] = {
      if (text.indexOf('\n') < 0) return Array(text)
      val all = allLines
      var n = all.length
      while (n > 1 && all(n - 1).isEmpty) n -= 1
      if (n == 1 && all(0).isEmpty && text.nonEmpty) Array.empty
      else if (n == all.length) all
      else java.util.Arrays.copyOf(all, n)
    }

    def allLines: Array[String] = {
      val out = new java.util.ArrayList[String]
      var start = 0
      var nl = text.indexOf('\n')
      while (nl >= 0) {
        out.add(text.substring(start, nl))
        start = nl + 1
        nl = text.indexOf('\n', start)
      }
      out.add(text.substring(start))
      out.toArray(new Array[String](out.size))
    }
  }

  private def moveHits[M](
      hits: List[(Rect, Handlers[M])],
      dy: Int,
      dx: Int
  ): List[(Rect, Handlers[M])] =
    if (dy == 0 && dx == 0) hits else hits.map { case (r, h) => (r.moved(dy, dx), h) }

  /* For parents that don't put every line of a child in the same column */
  private def moveHitsByLine[M](
      hits: List[(Rect, Handlers[M])],
      dy: Int,
      dx: Int => Int
  ): List[(Rect, Handlers[M])] =
    hits.map { case (r, h) => (r.moved(dy, dx(r.top)), h) }

  def sized[M](build: (Int, Int) => View[M]): Sized[M] = Sized(build)

  /* As tall as its room: give it one with .fill or .fixedHeight */
  def viewport[A](at: Viewport, moved: Viewport => A): ViewportOf[A] = new ViewportOf(at, moved)

  /* A cursor that keys, clicks and the wheel move, sending `moved`; Enter sends `picked` */
  def selectList[A, B](
      list: SelectList[A],
      moved: SelectList[A] => B,
      picked: A => B
  ): SelectListOf[A, B] = new SelectListOf(list, moved, picked)

  type Element = View[Nothing]

  trait View[+M] {
    def render: String
    def draw(room: Room): Drawn[M] = Drawn(render)
    final def draw: Drawn[M] = draw(Room.Natural)
    final def renderIn(width: Int, height: Int): String = draw(Room(width, height)).text

    final def fill: Fill[M] = Fill(this, across = true, down = true)
    final def fillWidth: Fill[M] = Fill(this, across = true, down = false)
    final def fillHeight: Fill[M] = Fill(this, across = false, down = true)
    final def fixedWidth(width: Int): Fixed[M] = this match {
      case f: Fixed[M @unchecked] => f.copy(columns = Some(width))
      case other                  => Fixed(other, Some(width), None)
    }
    final def fixedHeight(height: Int): Fixed[M] = this match {
      case f: Fixed[M @unchecked] => f.copy(rows = Some(height))
      case other                  => Fixed(other, None, Some(height))
    }

    final def onClick[N >: M](msg: N): View[N] = attach(Handlers(click = Some(msg)))
    final def onScroll[N >: M](f: Int => N): View[N] = attach(Handlers(scroll = Some(f)))
    /* Inside a focusable, only while it has focus */
    final def onKey[N >: M](f: PartialFunction[Key, N]): View[N] =
      attach(Handlers(key = Some(f.lift)))

    /* Tab and Shift-Tab move focus in screen order, a click focuses, the first starts focused */
    final def focusable(name: String): View[M] = around(Focusable(name, _))
    /* Not generic in N >: M, or 2.13 can't type `_.border(...)`. Final, and its result is only
     * ever seen as this view's own type, so the unchecked variance can't leak */
    final def focusStyle(f: View[M @uncheckedVariance] => View[M @uncheckedVariance]): View[M] =
      around[M](WhenFocused(f, _))
    /* Not `map`: with String => Text in scope, that would shadow "text".map */
    final def mapMsg[N](f: M => N): View[N] = MapMsg(f, this)

    final def clickAt(row: Int, col: Int): Option[M] = draw.clickAt(row, col)
    final def scrollAt(delta: Int, row: Int, col: Int): Option[M] = draw.scrollAt(delta, row, col)
    final def pressKey(key: Key): Option[M] = draw.keyPress(key)
    final def pressKey(key: Key, focus: String): Option[M] =
      draw(Room(focus = Some(focus))).keyPress(key, Some(focus))
    final def focusOrder: List[String] = draw.focusOrder

    private[layoutz] def withBorder(border: Border): View[M] = this

    private def attach[N >: M](h: Handlers[N]): View[N] = around[N](OnEvent(h, _))

    /* keep AutoCentered outermost so the enclosing layout still sees and centres it */
    private def around[N >: M](wrap: View[N] => View[N]): View[N] = this match {
      case a: AutoCentered[M @unchecked] => AutoCentered(wrap(a.element))
      case other                         => wrap(other)
    }

    final def width: Width = textWidth(render)

    final def height: Height = {
      val rendered = render
      if (rendered.isEmpty) 1
      else rendered.count(_ == '\n') + 1
    }

    final def center(width: Int): Centered[M] = Centered(this, width)
    final def center(): AutoCentered[M] = AutoCentered(this)
    final def leftAlign(width: Int): LeftAligned[M] = LeftAligned(this, width)
    final def rightAlign(width: Int): RightAligned[M] = RightAligned(this, width)
    final def pad(padding: Int): Padded[M] = Padded(this, padding)
    final def wrap(width: Int): Wrapped[M] = Wrapped(this, width)
    final def truncate(maxWidth: Int, ellipsis: String = "..."): Truncated[M] =
      Truncated(this, maxWidth, ellipsis)
    final def underline(char: Element = Text("─"), color: Color = Color.NoColor): Underline[M] =
      Underline(this, char.render, if (color == Color.NoColor) None else Some(color))
    @deprecated("Use underline(char, color) instead", "0.6.0")
    final def underlineColored(char: Element, color: Color): Underline[M] =
      underline(char, color)
    final def justify(width: Int): Justified[M] = Justified(this, width)
    final def justifyAll(width: Int): Justified[M] = Justified(this, width, justifyLastLine = true)
    final def margin(prefix: Element): Margin[M] = Margin(prefix.render, Seq(this), None)
    final def marginColored(prefix: Element, color: Color): Margin[M] =
      Margin(prefix.render, Seq(this), Some(color))
    final def color(c: Color): Colored[M] = Colored(c, this)
    final def style(s: Style): Styled[M] = Styled(s, this)
    final def colorBg(c: Color): BgColored[M] = BgColored(c, this)
    final def putStrLn: Unit = println(render)

  }

  abstract class Container[+M] extends View[M] {
    override def draw(room: Room): Drawn[M]
    final def render: String = draw.text
  }

  /* Skips escapes the way Screen.parse does, so measured and drawn widths agree */
  private def stripAnsiCodes(text: String): String =
    if (text.indexOf(Ansi.ESC) < 0) text
    else {
      val sb = new java.lang.StringBuilder(text.length)
      var i = 0
      while (i < text.length)
        if (text.charAt(i) == '\u001b' && i + 1 < text.length) i = Ansi.escapeEnd(text, i)
        else { sb.append(text.charAt(i)); i += 1 }
      sb.toString
    }

  /** Terminal cell width of a single Unicode code point: 0 for combining marks, 2 for wide (CJK /
    * fullwidth / emoji), 1 otherwise.
    *
    * Operating on a code point (not a UTF-16 `Char`) means narrow astral characters, e.g.
    * mathematical alphanumerics and musical symbols in U+10000..U+1EFFF.. correctly measure 1,
    * rather than 2 as they did when each surrogate half was counted on its own.
    */
  private[layoutz] def codePointWidth(cp: Int): Int = {
    import Unicode._
    if (cp < ASCII_FAST_PATH_END) 1
    else if (cp == KITTY_PLACEHOLDER) 1
    /* box drawing, blocks, braille, arrows: most of what a TUI draws past ASCII */
    else if (cp >= 0x2400 && cp < 0x25fd) 1
    else if (cp >= 0x2100 && cp < 0x2cef) if (WIDE_SYMBOLS.get(cp)) 2 else 1
    else if (ZERO_WIDTH.get(cp)) 0
    else if (cp >= COMBINING_DIACRITICAL._1 && cp < COMBINING_DIACRITICAL._2) 0
    else if (cp >= HANGUL_JAMO._1 && cp < HANGUL_JAMO._2) 2
    else if (cp >= CJK_MAIN._1 && cp < CJK_MAIN._2) 2
    else if (cp >= HANGUL_SYLLABLES._1 && cp < HANGUL_SYLLABLES._2) 2
    else if (cp >= CJK_COMPAT_IDEOGRAPHS._1 && cp < CJK_COMPAT_IDEOGRAPHS._2) 2
    else if (cp >= VERTICAL_FORMS._1 && cp < VERTICAL_FORMS._2) 2
    else if (cp >= CJK_COMPAT_FORMS._1 && cp < CJK_COMPAT_FORMS._2) 2
    else if (cp >= FULLWIDTH_FORMS._1 && cp < FULLWIDTH_FORMS._2) 2
    else if (cp >= FULLWIDTH_SYMBOLS._1 && cp < FULLWIDTH_SYMBOLS._2) 2
    else if (cp >= EMOJI_START) 2
    else if (cp >= SUPPLEMENTARY_IDEOGRAPHS._1 && cp < SUPPLEMENTARY_IDEOGRAPHS._2) 2
    else if (cp >= TERTIARY_IDEOGRAPHS._1 && cp < TERTIARY_IDEOGRAPHS._2) 2
    else 1
  }

  /* Of the code point at i. An emoji selector takes the second cell of a narrow character, and
   * none after a wide one */
  private[layoutz] def widthAt(text: String, i: Int, cp: Int): Int =
    if (cp != Unicode.EMOJI_SELECTOR) codePointWidth(cp)
    else if (i > 0 && codePointWidth(text.codePointBefore(i)) == 2) 0
    else 1

  /** Calculate real terminal width of string (handles ANSI, emoji, CJK).
    *
    * Iterates by Unicode code point rather than UTF-16 `Char`, so astral characters (stored as
    * surrogate pairs) are measured exactly once via [[codePointWidth]] instead of having each
    * surrogate counted separately.
    */
  def realLength(text: String): Int = realLength(text, 0, text.length)

  /* Of text(from until to), skipping escapes the way Screen.parse does */
  private[layoutz] def realLength(text: String, from: Int, to: Int): Int = {
    var i = from
    var total = 0
    while (i < to) {
      val c = text.charAt(i)
      if (c < Unicode.ASCII_FAST_PATH_END && c != '\u001b') { total += 1; i += 1 }
      else if (c == '\u001b' && i + 1 < to) i = Ansi.escapeEnd(text, i)
      else {
        val cp = text.codePointAt(i)
        total += widthAt(text, i, cp)
        i += Character.charCount(cp)
      }
    }
    total
  }

  /* Flatten multiline elements to single line for components that need single-line content */
  private def flattenToSingleLine(element: Element): String = {
    val r = element.render
    if (r.indexOf('\n') < 0) r else r.splitLines.mkString(" ")
  }

  sealed trait Color {
    def code: String

    /* The foreground code's background twin: 3x to 4x, 9x to 10x, 38 - 48 ... */
    def bgCode: String = code match {
      case ""                       => ""
      case c if c.startsWith("38;") => "48" + c.drop(2)
      case c                        => (c.toInt + 10).toString
    }

    def apply[M](element: View[M]): Colored[M] = Colored(this, element)

    def apply(text: String): Colored[Nothing] = Colored(this, Text(text))

    def bg[M](element: View[M]): BgColored[M] = BgColored(this, element)

    def bg(text: String): BgColored[Nothing] = BgColored(this, Text(text))
  }

  object Color {
    /* Sets nothing: for the other branch of a conditional */
    case object NoColor extends Color { val code = "" }

    case object Black extends Color { val code = "30" }
    case object Red extends Color { val code = "31" }
    case object Green extends Color { val code = "32" }
    case object Yellow extends Color { val code = "33" }
    case object Blue extends Color { val code = "34" }
    case object Magenta extends Color { val code = "35" }
    case object Cyan extends Color { val code = "36" }
    case object White extends Color { val code = "37" }

    case object BrightBlack extends Color { val code = "90" }
    case object BrightRed extends Color { val code = "91" }
    case object BrightGreen extends Color { val code = "92" }
    case object BrightYellow extends Color { val code = "93" }
    case object BrightBlue extends Color { val code = "94" }
    case object BrightMagenta extends Color { val code = "95" }
    case object BrightCyan extends Color { val code = "96" }
    case object BrightWhite extends Color { val code = "97" }

    /* The 256-colour palette, 0 to 255 */
    final case class Full(colorCode: Int) extends Color {
      val code = s"38;5;$colorCode"
    }

    /* 24-bit */
    final case class True(r: Int, g: Int, b: Int) extends Color {
      val code = s"38;2;$r;$g;$b"
    }

  }

  sealed trait Style {
    def code: String

    def ++(other: Style): CombinedStyle = CombinedStyle(this, other)
  }

  final case class CombinedStyle(first: Style, second: Style) extends Style {
    def code: String = first.code /* only the first: Styled joins them all through flatten */

    override def ++(other: Style): CombinedStyle = CombinedStyle(this, other)

    def flatten: List[Style] = {
      val firstStyles = first match {
        case c: CombinedStyle => c.flatten
        case s                => List(s)
      }
      val secondStyles = second match {
        case c: CombinedStyle => c.flatten
        case s                => List(s)
      }
      firstStyles ++ secondStyles
    }

  }

  object Style {
    /* Sets nothing: for the other branch of a conditional */
    case object NoStyle extends Style { val code = "" }

    case object Bold extends Style { val code = "1" }
    case object Dim extends Style { val code = "2" }
    case object Italic extends Style { val code = "3" }
    case object Underline extends Style { val code = "4" }
    case object Blink extends Style { val code = "5" }
    case object Reverse extends Style { val code = "7" }
    case object Hidden extends Style { val code = "8" }
    case object Strikethrough extends Style { val code = "9" }
  }

  private def wrapAnsi(color: Color, content: String): String =
    if (color.code.isEmpty) content
    else Ansi.wrap(color.code, content)

  private def wrapBgAnsi(color: Color, content: String): String =
    if (color.bgCode.isEmpty) content
    else Ansi.wrap(color.bgCode, content)

  private def wrapStyle(style: Style, content: String): String =
    if (style.code.isEmpty) content
    else Ansi.wrap(style.code, content)

  /** Re-apply an ANSI code after every inner reset so nested colors don't break the outer wrapper
    */
  private def penOf(codes: String): Screen.Attr = Screen.penFor(Screen.Plain, codes)

  private def colorPen(color: Option[Color]): Screen.Attr =
    color.filter(_.code.nonEmpty).fold(Screen.Plain)(c => penOf(c.code))

  /* Each cell takes the pen where it doesn't set its own: colour round a coloured part colours
   * the rest */
  private def recolored[M](d: Drawn[M], codes: String): Drawn[M] =
    if (codes.isEmpty) d
    else
      new Screen.Sketch(d.lineCount)
        .place(d, 0, 0, count = d.lineCount, pen = penOf(codes))
        .done(d.hits)

  /* Pieces side by side on row y, each (text, how many times) */
  private def edge(s: Screen.Sketch, y: Int, pieces: (String, Int)*): Unit =
    pieces.foldLeft(0) { case (x, (p, n)) =>
      val d = Screen.piece(p)
      s.tile(d, x, y, across = n)
      x + n * d.width
    }

  /* `rows` lines of d between `left` and `right`, padded to `innerWidth`, under `top` and over
   * `bottom` */
  private def framed[M](
      d: Drawn[M],
      lines: Int,
      rows: Int,
      innerWidth: Int,
      top: Seq[(String, Int)],
      left: String,
      right: String,
      bottom: Seq[(String, Int)],
      hits: List[(Rect, Handlers[M])]
  ): Drawn[M] = {
    val s = new Screen.Sketch(rows + 2)
    val l = Screen.piece(left)
    edge(s, 0, top: _*)
    s.tile(l, 0, 1, down = rows)
      .place(d, l.width, 1, count = lines, padTo = innerWidth, padRows = rows)
      .text(right, l.width + innerWidth, 1, down = rows)
    edge(s, rows + 1, bottom: _*)
    s.done(hits)
  }

  final case class Colored[+M](color: Color, element: View[M])
      extends Container[M]
      with Decoration {
    override private[layoutz] def withBorder(border: Border): Colored[M] =
      copy(element = element.withBorder(border))

    override def draw(room: Room): Drawn[M] = {
      val d = element.draw(room)
      recolored(d, color.code)
    }

  }

  final case class BgColored[+M](color: Color, element: View[M])
      extends Container[M]
      with Decoration {
    override private[layoutz] def withBorder(border: Border): BgColored[M] =
      copy(element = element.withBorder(border))

    override def draw(room: Room): Drawn[M] = {
      val d = element.draw(room)
      recolored(d, color.bgCode)
    }

  }

  final case class Styled[+M](style: Style, element: View[M])
      extends Container[M]
      with Decoration {
    override private[layoutz] def withBorder(border: Border): Styled[M] =
      copy(element = element.withBorder(border))

    override def draw(room: Room): Drawn[M] = {
      val d = element.draw(room)
      val codes = style match {
        case combined: CombinedStyle =>
          combined.flatten.map(_.code).filter(_.nonEmpty).mkString(";")
        case _ => style.code
      }
      recolored(d, codes)
    }

  }

  final case class Text(content: String) extends Element {
    def render: String = content
  }

  case object LineBreak extends Element {
    def render: String = "\n"
  }

  /** An inline image rendered via the kitty graphics protocol using Unicode placeholders, so it
    * composes like any other [[Element]]: it measures exactly `cols` wide and `rows` tall and drops
    * into `box`, `row`, `table`, `center`, …
    */
  final case class KittyImage(
      payload: Array[Byte],
      format: Int,
      cols: Int,
      rows: Int,
      pxW: Int = 0,
      pxH: Int = 0,
      alt: String = "",
      idOverride: Option[Int] = None
  ) extends Element {
    private val maxCells = Unicode.ROW_COLUMN_DIACRITICS.length
    require(cols >= 1 && rows >= 1, "KittyImage cols/rows must be >= 1")
    require(
      cols <= maxCells && rows <= maxCells,
      s"KittyImage cols/rows must be <= $maxCells (the diacritics table size)"
    )
    require(
      format == KittyProtocol.FORMAT_PNG ||
        ((format == KittyProtocol.FORMAT_RGB || format == KittyProtocol.FORMAT_RGBA)
          && pxW > 0 && pxH > 0),
      "raw RGB/RGBA images (format 24/32) require pxW > 0 and pxH > 0"
    )

    /** Deterministic 24-bit image id (content hash unless overridden). Stable across redraws so a
      * runtime can transmit each distinct image only once.
      */
    lazy val id: Int = KittyProtocol.imageId(payload, idOverride)

    def render: String = KittyProtocol.transmit(this) + KittyProtocol.placement(this)
  }

  /** Kitty graphics protocol encoder. Split into `transmit` (sends the image bytes once) and
    * `placement` (the cell grid of Unicode placeholders) so a runtime can cache transmits across
    * frames.
    */
  object KittyProtocol {
    val FORMAT_PNG = 100
    val FORMAT_RGB = 24
    val FORMAT_RGBA = 32

    private val APC_G = Ansi.APC + "G"
    private val ALPHABET =
      "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"

    /** Standard base64 (RFC 4648, `+/` alphabet, `=` padding). Shipped inline so we don't depend on
      * `java.util.Base64` (absent on Scala.js / Native). One 4-char group per 3 input bytes; the
      * final group is `=`-padded.
      */
    def base64(data: Array[Byte]): String =
      data.grouped(3).map { g =>
        val b0 = g(0) & 0xff
        val b1 = if (g.length > 1) g(1) & 0xff else 0
        val b2 = if (g.length > 2) g(2) & 0xff else 0
        val triple = (b0 << 16) | (b1 << 8) | b2
        val c0 = ALPHABET((triple >> 18) & 0x3f)
        val c1 = ALPHABET((triple >> 12) & 0x3f)
        val c2 = if (g.length > 1) ALPHABET((triple >> 6) & 0x3f) else '='
        val c3 = if (g.length > 2) ALPHABET(triple & 0x3f) else '='
        s"$c0$c1$c2$c3"
      }.mkString

    /** 24-bit image id: an explicit override (masked, forced non-zero) or a FNV-1a content hash of
      * the payload masked to 24 bits.
      */
    def imageId(payload: Array[Byte], idOverride: Option[Int]): Int = {
      val raw = idOverride.getOrElse {
        payload.foldLeft(0x811c9dc5)((h, b) => (h ^ (b & 0xff)) * 0x01000193)
      }
      val id = raw & 0xffffff
      if (id == 0) 1 else id
    }

    private def cp2str(cp: Int): String =
      if (cp < 0x10000) cp.toChar.toString
      else {
        val v = cp - 0x10000
        new String(Array((0xd800 + (v >> 10)).toChar, (0xdc00 + (v & 0x3ff)).toChar))
      }

    /** Transmit block: base64 the payload, chunk into <=4096-char escapes. Every chunk carries
      * `i=<id>` (not just the first) so [[dedupeTransmits]] can drop all chunks of an already-sent
      * image.
      */
    def transmit(img: KittyImage): String = {
      val b64 = base64(img.payload)
      val chunks = if (b64.isEmpty) Vector("") else b64.grouped(4096).toVector
      val dims =
        if (img.format == FORMAT_PNG) "" else s",s=${img.pxW},v=${img.pxH}"
      val firstKeys =
        s"a=T,U=1,i=${img.id},f=${img.format},c=${img.cols},r=${img.rows}$dims,q=2"
      val contKeys = s"i=${img.id},q=2"
      val lastIdx = chunks.length - 1
      chunks.zipWithIndex.map { case (chunk, idx) =>
        val m = if (idx == lastIdx) 0 else 1
        val keys = if (idx == 0) s"$firstKeys,m=$m" else s"$contKeys,m=$m"
        s"$APC_G$keys;$chunk${Ansi.ST}"
      }.mkString
    }

    /** Strip transmit blocks whose image id is already in `sentIds`, and add new ids to the set as
      * their first block is encountered..
      */
    def dedupeTransmits(
        rendered: String,
        sentIds: scala.collection.mutable.Set[Int]
    ): String = {
      @scala.annotation.tailrec
      def walk(i: Int, acc: List[String]): String =
        if (i >= rendered.length) acc.reverse.mkString
        else rendered.indexOf(APC_G, i) match {
          case -1 =>
            (rendered.substring(i) :: acc).reverse.mkString
          case esc =>
            val preamble = rendered.substring(i, esc)
            rendered.indexOf(Ansi.ST, esc + 3) match {
              case -1 =>
                /* unterminated: kept as it is rather than cut */
                (rendered.substring(esc) :: preamble :: acc).reverse.mkString
              case end =>
                val blockEnd = end + 2
                val semi = rendered.indexOf(';', esc + 3)
                val keysEnd =
                  if (semi < 0 || semi > blockEnd) blockEnd else semi
                val id = parseIdKey(rendered.substring(esc + 3, keysEnd))
                val keep =
                  if (id != 0 && sentIds.contains(id)) ""
                  else {
                    if (id != 0) sentIds += id
                    rendered.substring(esc, blockEnd)
                  }
                walk(blockEnd, keep :: preamble :: acc)
            }
        }

      if (rendered.indexOf(Ansi.ESC) < 0) rendered else walk(0, Nil)
    }

    /* The `i=<digits>` among an escape's keys; 0 if there's none */
    private def parseIdKey(keys: String): Int =
      keys.split(',').collectFirst {
        case k if k.startsWith("i=") =>
          val digits = k.drop(2).takeWhile(_.isDigit)
          if (digits.isEmpty) 0 else digits.toInt
      }.getOrElse(0)

    /** Placement grid: one line per row of `U+10EEEE` placeholders, image id carried in the fg
      * colour and cell coords in two combining diacritics. Only the first cell of each row
      * carries...
      */
    def placement(img: KittyImage): String = {
      import Unicode._
      val placeholder = cp2str(KITTY_PLACEHOLDER)
      val id = img.id
      val fg = s"${Ansi.CSI}38;2;${(id >> 16) & 0xff};${(id >> 8) & 0xff};${id & 0xff}m"
      val reset = Ansi.RESET
      val col0 = cp2str(ROW_COLUMN_DIACRITICS(0))
      (0 until img.rows).map { row =>
        val firstCell = placeholder + cp2str(ROW_COLUMN_DIACRITICS(row)) + col0
        s"$fg$firstCell${placeholder * (img.cols - 1)}$reset"
      }.mkString("\n")
    }
  }

  /** Inline PNG image sized to a `cols`x`rows` cell footprint. The terminal decodes the PNG and
    * fits it into that box; layout math uses `cols`/`rows`.
    */
  def kittyImage(bytes: Array[Byte], cols: Int, rows: Int, alt: String = ""): KittyImage =
    KittyImage(bytes, KittyProtocol.FORMAT_PNG, cols, rows, alt = alt)

  /** Inline raw RGB image (`format 24`): `pxW`x`pxH` source pixels shown in a `cols`x`rows` cell
    * footprint.
    */
  def kittyRGB(pixels: Array[Byte], pxW: Int, pxH: Int, cols: Int, rows: Int): KittyImage =
    KittyImage(pixels, KittyProtocol.FORMAT_RGB, cols, rows, pxW = pxW, pxH = pxH)

  /* Inline raw RGBA image (`format 32`): like [[kittyRGB]] with an alpha channel. */
  def kittyRGBA(pixels: Array[Byte], pxW: Int, pxH: Int, cols: Int, rows: Int): KittyImage =
    KittyImage(pixels, KittyProtocol.FORMAT_RGBA, cols, rows, pxW = pxW, pxH = pxH)

  final case class Margin[+M](
      prefix: String,
      elements: Seq[View[M]],
      color: Option[Color] = None
  ) extends Container[M] {

    override def draw(room: Room): Drawn[M] = {
      val content =
        if (elements.length == 1) elements.head else Layout(elements)
      val d = content.draw(room.shrink(realLength(prefix) + 1, 0))
      val p = Screen.piece(prefix)
      val n = d.lineCount
      new Screen.Sketch(n)
        .tile(p, 0, 0, down = n, pen = colorPen(color))
        .blank(p.width, 0, 1, n)
        .place(d, p.width + 1, 0, count = n)
        .done(moveHits(d.hits, 0, p.width + 1))
    }

  }

  final case class Underline[+M](
      element: View[M],
      underlineChar: String = "─",
      color: Option[Color] = None
  ) extends Container[M] {

    override def draw(room: Room): Drawn[M] = {
      val d = element.draw(room.unsized)
      val maxWidth = d.width

      if (maxWidth == 0) return d

      val underline = if (underlineChar.length >= maxWidth) {
        underlineChar.take(maxWidth)
      } else {
        val repeats = maxWidth / underlineChar.length
        val remainder = maxWidth % underlineChar.length
        (underlineChar * repeats) + underlineChar.take(remainder)
      }

      new Screen.Sketch(d.height + 1)
        .place(d, 0, 0)
        .text(underline, 0, d.height, pen = colorPen(color))
        .done(d.hits)
    }

  }

  /* Each one's lines padded to its width, `spacing` apart */
  private def sideBySide[M](
      drawn: IndexedSeq[Drawn[M]],
      spacing: Int,
      trim: Boolean = false
  ): Drawn[M] = {
    val height = drawn.map(_.lineCount).max
    val s = new Screen.Sketch(height)
    val hits = List.newBuilder[(Rect, Handlers[M])]
    var x = 0
    drawn.zipWithIndex.foreach { case (d, e) =>
      if (e > 0) { s.blank(x, 0, spacing, height); x += spacing }
      s.place(d, x, 0, count = d.lineCount, padTo = d.width, padRows = height)
      hits ++= moveHits(d.hits, 0, x)
      x += d.width
    }
    if (trim) s.trim()
    s.done(hits.result())
  }

  private def stackDrawn[M](pieces: Seq[Drawn[M]]): Drawn[M] =
    if (pieces.isEmpty) Drawn("")
    else {
      var rows = 0
      pieces.foreach(p => rows += p.height)
      val s = new Screen.Sketch(rows)
      val hits = List.newBuilder[(Rect, Handlers[M])]
      var row = 0
      pieces.foreach { p =>
        if (p.hits.nonEmpty) hits ++= moveHits(p.hits, row, 0)
        s.place(p, 0, row)
        row += p.height
      }
      s.done(hits.result())
    }

  /* `rest` is as wide as `first` */
  private def hangDrawn[M](first: String, rest: String, d: Drawn[M]): Drawn[M] = {
    val f = Screen.piece(first)
    val n = math.max(1, d.lineCount)
    new Screen.Sketch(n)
      .tile(f, 0, 0)
      .text(rest, 0, 1, down = n - 1)
      .place(d, f.width, 0, count = d.lineCount)
      .done(moveHits(d.hits, 0, f.width))
  }

  /* A list inside is numbered on its own, one level in */
  final case class OrderedList[+M](items: Seq[View[M]]) extends Container[M] {

    /* 1, a, i, then round again */
    private def getNumbering(index: Int, level: Int): String = level % 3 match {
      case 0 => (index + 1).toString
      case 1 => ('a' + index).toChar.toString
      case 2 => toRomanNumeral(index + 1)
    }

    private def toRomanNumeral(n: Int): String = {
      val mappings = Seq((10, "x"), (9, "ix"), (5, "v"), (4, "iv"), (1, "i"))

      def convert(num: Int, remaining: Seq[(Int, String)]): String =
        if (num == 0 || remaining.isEmpty) ""
        else {
          val (value, symbol) = remaining.head
          if (num >= value) symbol + convert(num - value, remaining)
          else convert(num, remaining.tail)
        }

      convert(n, mappings)
    }

    override def draw(room: Room): Drawn[M] = drawAtLevel(0, room)

    private def drawAtLevel(level: Int, room: Room): Drawn[M] = {
      if (items.isEmpty) return Drawn("")

      val indent = "  " * level
      val (_, pieces) = items.foldLeft((0, Seq.empty[Drawn[M]])) { case ((num, acc), item) =>
        item match {
          case nestedList: OrderedList[M @unchecked] =>
            (num, acc :+ nestedList.drawAtLevel(level + 1, room))
          case other =>
            val number = getNumbering(num, level)
            val lineIndent = indent + " " * (number.length + 2)
            (num + 1, acc :+ hangDrawn(s"$indent$number. ", lineIndent, other.draw(room.unsized)))
        }
      }
      stackDrawn(pieces)
    }

  }

  final case class UnorderedList[+M](items: Seq[View[M]], bullet: String = "•")
      extends Container[M] {

    override def draw(room: Room): Drawn[M] = drawAtLevel(0, room)

    private def drawAtLevel(level: Int, room: Room): Drawn[M] = {
      if (items.isEmpty) return Drawn("")

      /* the default bullet changes with depth; one given is kept at every level */
      val currentBullet =
        if (bullet == "•") Glyphs.BULLET_STYLES(level % Glyphs.BULLET_STYLES.length)
        else bullet

      stackDrawn(items.map {
        case nestedList: UnorderedList[M @unchecked] =>
          nestedList.drawAtLevel(level + 1, room)
        case other =>
          val indent = "  " * level
          val lineIndent = indent + " " * (currentBullet.length + 1)
          hangDrawn(s"$indent$currentBullet ", lineIndent, other.draw(room.unsized))
      })
    }

  }

  final case class Centered[+M](element: View[M], targetWidth: Int) extends Container[M] {

    override def draw(room: Room): Drawn[M] = centerDrawn(element.draw(room.unsized), targetWidth)

  }

  /* The block centred as one: every line gets the same left padding */
  private def centerDrawn[M](d: Drawn[M], targetWidth: Int): Drawn[M] =
    if (d.width >= targetWidth) d
    else {
      val left = (targetWidth - d.width + 1) / 2
      val n = d.lineCount
      new Screen.Sketch(n)
        .blank(0, 0, left, n)
        .place(d, left, 0, count = n, padTo = targetWidth - left, padRows = n)
        .done(moveHits(d.hits, 0, left))
    }

  /* Centred in the width its parent lays it out in */
  final case class AutoCentered[+M](element: View[M]) extends Container[M] {
    override def draw(room: Room): Drawn[M] = element.draw(room)
  }

  final case class LeftAligned[+M](element: View[M], targetWidth: Int) extends Container[M] {

    override def draw(room: Room): Drawn[M] = {
      val d = element.draw(room.unsized)
      val n = d.lineCount
      new Screen.Sketch(n).place(d, 0, 0, count = n, padTo = targetWidth, padRows = n).done(d.hits)
    }

  }

  final case class RightAligned[+M](element: View[M], targetWidth: Int) extends Container[M] {

    override def draw(room: Room): Drawn[M] = {
      val d = element.draw(room.unsized)
      val shifts = d.widths.take(d.lineCount).map(w => math.max(0, targetWidth - w))
      val s = new Screen.Sketch(shifts.length)
      shifts.indices.foreach { i =>
        s.blank(0, i, shifts(i)).place(d, shifts(i), i, from = i, count = 1)
      }
      val hits = moveHitsByLine(d.hits, 0, line => if (line < shifts.length) shifts(line) else 0)
      s.done(hits)
    }

  }

  /* Text wrapping element that breaks long lines at word boundaries. Reflowed text can't keep
   * mouse regions: they survive only if nothing needed wrapping. */
  final case class Wrapped[+M](element: View[M], maxWidth: Int) extends Container[M] {

    override def draw(room: Room): Drawn[M] = {
      val d = element.draw(room.unsized)
      val lines = d.text.splitLines

      val text = lines.flatMap(wrapLine).mkString("\n")
      Drawn(text, if (text == d.text) d.hits else Nil)
    }

    private def wrapLine(line: String): Seq[String] =
      if (line.length <= maxWidth) Seq(line)
      else {
        val words = line.split(" ", -1)
        val (current, lines) = words.foldLeft(("", Seq.empty[String])) { case ((cur, acc), word) =>
          val test = if (cur.isEmpty) word else cur + " " + word
          if (test.length <= maxWidth) (test, acc)
          else if (cur.nonEmpty) (word, acc :+ cur)
          else ("", acc :+ word)
        }
        val result = if (current.nonEmpty) lines :+ current else lines
        if (result.isEmpty) Seq("") else result
      }

  }

  /** Text justification - wraps and makes each line fit exactly the target width by distributing
    * spaces. Reflowed text drops mouse regions.
    */
  final case class Justified[+M](
      element: View[M],
      targetWidth: Int,
      justifyLastLine: Boolean = false
  ) extends View[M] {

    def render: String = {
      val content = element.render
      val lines = content.splitLines

      val allLines = lines.flatMap(wrapLine)

      allLines.zipWithIndex
        .map { case (line, index) =>
          val isLastLine = index == allLines.length - 1
          if (isLastLine && !justifyLastLine && allLines.length > 1) {
            line
          } else {
            justifyLine(line, targetWidth)
          }
        }
        .mkString("\n")
    }

    private def wrapLine(line: String): Seq[String] =
      if (line.length <= targetWidth) Seq(line)
      else {
        val words = line.split(" ", -1)
        val (current, lines) = words.foldLeft(("", Seq.empty[String])) { case ((cur, acc), word) =>
          val test = if (cur.isEmpty) word else cur + " " + word
          if (test.length <= targetWidth) (test, acc)
          else if (cur.nonEmpty) (word, acc :+ cur)
          else ("", acc :+ word)
        }
        val result = if (current.nonEmpty) lines :+ current else lines
        if (result.isEmpty) Seq("") else result
      }

    private def justifyLine(line: String, width: Int): String = {
      val trimmedLine = line.trim
      if (trimmedLine.length >= width) {
        return trimmedLine
      }

      val words = trimmedLine.split("\\s+").filter(_.nonEmpty)
      if (words.length <= 1) {
        return trimmedLine.padTo(width, ' ')
      }

      val totalWordLength = words.map(_.length).sum
      val totalSpacesNeeded = width - totalWordLength
      val gaps = words.length - 1

      if (gaps == 0) {
        return trimmedLine.padTo(width, ' ')
      }

      val baseSpaces = totalSpacesNeeded / gaps
      val extraSpaces = totalSpacesNeeded % gaps

      val result = new StringBuilder()
      for (i <- words.indices) {
        result.append(words(i))
        if (i < words.length - 1) {
          result.append(" " * baseSpaces)
          if (i < extraSpaces) {
            result.append(" ")
          }
        }
      }

      result.toString
    }

  }

  final case class HorizontalRule(
      char: String = "─",
      ruleWidth: Option[Int] = None
  ) extends Element {

    def render: String = {
      val actualWidth = ruleWidth.getOrElse(Dimensions.DEFAULT_RULE_WIDTH)
      char * actualWidth
    }

    override def draw(room: Room): Drawn[Nothing] = Drawn(ruleAcross(char, room).getOrElse(render))

  }

  final case class HorizontalRuleBuilder(
      char: String = "─",
      ruleWidth: Option[Int] = None
  ) extends Element {

    def char(newChar: String): HorizontalRuleBuilder = copy(char = newChar)

    def width(newWidth: Int): HorizontalRuleBuilder =
      copy(ruleWidth = Some(newWidth))

    def render: String = {
      val actualWidth = ruleWidth.getOrElse(Dimensions.DEFAULT_RULE_WIDTH)
      char * actualWidth
    }

    override def draw(room: Room): Drawn[Nothing] = Drawn(ruleAcross(char, room).getOrElse(render))

  }

  private def ruleAcross(char: String, room: Room): Option[String] =
    room.widthToFill.map(w => Sizing.cutLine(char * (w / math.max(1, realLength(char)) + 1), w))

  final case class KeyValue[+M](pairs: Seq[(View[M], View[M])]) extends Container[M] {

    override def draw(room: Room): Drawn[M] = {
      if (pairs.isEmpty) return Drawn("")

      val drawnPairs = pairs.map { case (k, v) => (k.draw(room.unsized), v.draw(room.unsized)) }
      val maxKeyLength = drawnPairs.map(p => realLength(p._1.text)).max
      val alignmentPosition = maxKeyLength + 2

      stackDrawn(drawnPairs.map { case (key, value) =>
        val keyWithColon = s"${key.text}:"
        val spacesNeeded = alignmentPosition - realLength(keyWithColon)
        val padding = " " * math.max(1, spacesNeeded)
        /* the value starts on the key's last line, after it and the padding */
        val keyRows = keyWithColon.count(_ == '\n')
        val valueCol = realLength(keyWithColon.substring(keyWithColon.lastIndexOf('\n') + 1)) +
          padding.length
        Drawn(
          s"$keyWithColon$padding${value.text}",
          key.hits ++ moveHitsByLine(value.hits, keyRows, line => if (line == 0) valueCol else 0)
        )
      })
    }

  }

  final case class Table[+M](
      headers: Seq[View[M]],
      rows: Seq[Seq[View[M]]],
      borderStyle: Border = Border.Single
  ) extends Container[M] {
    override private[layoutz] def withBorder(border: Border): Table[M] =
      copy(borderStyle = border)

    override def draw(room: Room): Drawn[M] = {
      val columns = headers.length
      val cellRoom = room.unsized
      /* the header, then each row cut or padded to the header's columns */
      lazy val blank = Text("").draw(cellRoom)
      val cells = new Array[Array[Drawn[M]]](rows.length + 1)
      val heights = new Array[Int](cells.length)
      val columnWidths = new Array[Int](columns)
      var r = 0
      (headers +: rows).foreach { row =>
        val it = row.iterator
        val drawn = new Array[Drawn[M]](columns)
        var c = 0
        while (c < columns) {
          val d = if (it.hasNext) it.next().draw(cellRoom) else blank
          drawn(c) = d
          heights(r) = math.max(heights(r), d.lineCount)
          columnWidths(c) = math.max(columnWidths(c), d.width)
          c += 1
        }
        cells(r) = drawn
        r += 1
      }
      val borders = TableBorders(columnWidths.toSeq, borderStyle)

      /* Cell hits: columns start after "vl " and each "width + ' vl '", rows after the top
       * border, and the separator under the header */
      val sep = realLength(borderStyle.vLeft) + 2
      val columnLefts = columnWidths.scanLeft(realLength(borderStyle.vLeft) + 1)(_ + _ + sep)
      /* rows start under the top border, and under the separator after the header */
      val tops = new Array[Int](cells.length)
      tops(0) = 1
      for (r <- 1 until cells.length)
        tops(r) = tops(r - 1) + heights(r - 1) + (if (r == 1) 1 else 0)
      val hits =
        if (cells.forall(_.forall(_.hits.isEmpty))) Nil
        else
          cells.indices.toList.flatMap { r =>
            cells(r).toList.zip(columnLefts).flatMap { case (d, l) => moveHits(d.hits, tops(r), l) }
          }

      val (vl, vr) = (borderStyle.vLeft, borderStyle.vRight)
      val (left, mid, right) =
        (Screen.piece(s"$vl "), Screen.piece(s" $vl "), Screen.piece(s" $vr"))
      val height = heights.sum
      val sk = new Screen.Sketch(height + 3).text(borders.top, 0, 0)
      /* rows from until until, h tall from y: a border down each side and between the columns */
      def block(from: Int, until: Int, y: Int, h: Int): Unit = {
        sk.tile(left, 0, y, down = h)
        for (c <- 1 until columns) sk.tile(mid, columnLefts(c) - mid.width, y, down = h)
        sk.tile(right, columnLefts(columns) - mid.width, y, down = h)
        for (r <- from until until; c <- 0 until columns) {
          val d = cells(r)(c)
          sk.place(
            d,
            columnLefts(c),
            tops(r),
            count = d.lineCount,
            padTo = columnWidths(c),
            padRows = heights(r)
          )
        }
      }
      block(0, 1, 1, heights(0))
      sk.text(borders.separator, 0, 1 + heights(0))
      block(1, cells.length, 2 + heights(0), height - heights(0))
      sk.text(borders.bottom, 0, height + 2).done(hits)
    }

    private case class TableBorders(
        top: String,
        separator: String,
        bottom: String
    )

    private object TableBorders {

      def apply(widths: Seq[Int], style: Border): TableBorders = {
        val (tl, tr, bl, br) = (style.topLeft, style.topRight, style.bottomLeft, style.bottomRight)
        val (ht, hb) = (style.hTop, style.hBottom)
        val topSegments = widths.map(ht * _)
        val bottomSegments = widths.map(hb * _)

        val (teeDown, teeUp, teeLeft, teeRight, cross) = style match {
          case Border.None => (" ", " ", " ", " ", " ")
          case Border.Single | Border.Dashed | Border.Dotted | Border.Round =>
            ("┬", "┴", "┤", "├", "┼")
          case Border.Double   => ("╦", "╩", "╣", "╠", "╬")
          case Border.Thick    => ("┳", "┻", "┫", "┣", "╋")
          case Border.Ascii    => ("+", "+", "+", "+", "+")
          case Border.Block    => ("█", "█", "█", "█", "█")
          case Border.Markdown => ("|", "|", "|", "|", "|")
          case Border.InnerHalfBlock =>
            ("▄", "▀", "▌", "▐", "▄")
          case Border.OuterHalfBlock =>
            ("▀", "▄", "▐", "▌", "▀")
          case Border.Custom(_, h, _) =>
            (h, h, h, h, h)
        }

        TableBorders(
          top = topSegments.mkString(
            s"$tl$ht",
            s"$ht$teeDown$ht",
            s"$ht$tr"
          ),
          separator = topSegments.mkString(
            s"$teeRight$ht",
            s"$ht$cross$ht",
            s"$ht$teeLeft"
          ),
          bottom = bottomSegments.mkString(
            s"$bl$hb",
            s"$hb$teeUp$hb",
            s"$hb$br"
          )
        )
      }

    }

  }

  final case class InlineBar(label: Element, progress: Double) extends Element {

    def render: String = {
      val clampedProgress = math.max(0.0, math.min(1.0, progress))
      val filledSegments =
        (clampedProgress * Dimensions.PROGRESS_BAR_WIDTH).toInt
      val emptySegments = Dimensions.PROGRESS_BAR_WIDTH - filledSegments

      val bar = fullBar.substring(0, filledSegments * Glyphs.BAR_FILLED.length) +
        emptyBar.substring(0, emptySegments * Glyphs.BAR_EMPTY.length)
      val percentage = (clampedProgress * 100).toInt

      s"${flattenToSingleLine(label)} [$bar] $percentage%"
    }

  }

  /* bars are cut from these, rather than built a glyph at a time */
  private val fullBar = Glyphs.BAR_FILLED * Dimensions.PROGRESS_BAR_WIDTH
  private val emptyBar = Glyphs.BAR_EMPTY * Dimensions.PROGRESS_BAR_WIDTH

  final case class StatusCard[+M](
      label: View[M],
      content: View[M],
      borderStyle: Border = Border.Single
  ) extends Container[M] {
    override private[layoutz] def withBorder(border: Border): StatusCard[M] =
      copy(borderStyle = border)

    override def draw(room: Room): Drawn[M] = {
      val labelDrawn = label.draw(room.unsized)
      val contentDrawn = content.draw(room.unsized)

      val (labelLines, contentLines) = (labelDrawn.lineCount, contentDrawn.lineCount)
      val both = new Screen.Sketch(labelLines + contentLines)
        .place(labelDrawn, 0, 0, count = labelLines)
        .place(contentDrawn, 0, labelLines, count = contentLines)
        .done(Nil)
      val contentWidth = both.width + Dimensions.MIN_CONTENT_PADDING

      val (tl, tr, bl, br) =
        (borderStyle.topLeft, borderStyle.topRight, borderStyle.bottomLeft, borderStyle.bottomRight)
      val (ht, hb, vl, vr) =
        (borderStyle.hTop, borderStyle.hBottom, borderStyle.vLeft, borderStyle.vRight)

      val dx = realLength(vl) + 1
      framed(
        both,
        both.height,
        both.height,
        contentWidth,
        Seq(tl -> 1, ht -> (contentWidth + 2), tr -> 1),
        s"$vl ",
        s" $vr",
        Seq(bl -> 1, hb -> (contentWidth + 2), br -> 1),
        moveHits(labelDrawn.hits, 1, dx) ++ moveHits(contentDrawn.hits, 1 + labelLines, dx)
      )
    }

  }

  final case class TextInput(
      label: String,
      value: String,
      placeholder: String = "",
      active: Boolean = false
  ) extends Element {

    def render: String = {
      val displayValue = Option(value).filter(_.nonEmpty).getOrElse(placeholder)
      val cursor = if (active) "█" else ""
      val activeMarker = if (active) ">" else " "
      s"$activeMarker $label: $displayValue$cursor"
    }

  }

  final case class SingleChoice(
      label: String,
      options: Seq[String],
      selected: Int = 0,
      active: Boolean = false
  ) extends Element {

    def render: String = {
      val header = if (active) s"> $label" else s"  $label"
      val optionLines = options.zipWithIndex.map { case (opt, idx) =>
        val marker = if (idx == selected) "●" else "○"
        val highlight =
          if (active && idx == selected) s"  ► $marker $opt"
          else s"    $marker $opt"
        highlight
      }
      (header +: optionLines).mkString("\n")
    }

  }

  final case class MultiChoice(
      label: String,
      options: Seq[String],
      selected: Set[Int] = Set.empty,
      cursor: Int = 0,
      active: Boolean = false
  ) extends Element {

    def render: String = {
      val header =
        if (active) s"> $label (space to toggle, enter to confirm)"
        else s"  $label"
      val optionLines = options.zipWithIndex.map { case (opt, idx) =>
        val marker = if (selected.contains(idx)) "☑" else "☐"
        val highlight =
          if (active && idx == cursor) s"  ► $marker $opt"
          else s"    $marker $opt"
        highlight
      }
      (header +: optionLines).mkString("\n")
    }

  }

  /* Fields under a title, then errorMessage once showErrors is set */
  final case class Form[+M](
      title: String,
      fields: Seq[View[M]],
      activeField: Int = 0,
      showErrors: Boolean = false,
      errorMessage: Option[String] = None
  ) extends Container[M] {

    override def draw(room: Room): Drawn[M] = {
      val titleLine = s"=== $title ==="
      val errorLines = if (showErrors && errorMessage.isDefined) {
        Seq("", s"⚠ ${errorMessage.get}")
      } else Seq.empty

      stackDrawn((Drawn(titleLine) +: fields.map(_.draw(room.unsized))) ++ errorLines.map(Drawn(_)))
    }

  }

  final case class Spinner(
      label: String = "",
      frame: Int = 0,
      style: SpinnerStyle = SpinnerStyle.Dots
  ) extends Element {

    def render: String = {
      val spinChar = style.frames(frame % style.frames.length)
      Option(label)
        .filter(_.nonEmpty)
        .fold(spinChar)(l => s"$spinChar $l")
    }

    def nextFrame: Spinner = copy(frame = frame + 1)
  }

  sealed trait SpinnerStyle {
    def frames: Array[String]
  }

  object SpinnerStyle {

    case object Dots extends SpinnerStyle {
      val frames = Array("⠋", "⠙", "⠹", "⠸", "⠼", "⠴", "⠦", "⠧", "⠇", "⠏")
    }

    case object Line extends SpinnerStyle {
      val frames = Array("|", "/", "-", "\\")
    }

    case object Clock extends SpinnerStyle {
      val frames = Array("🕐", "🕑", "🕒", "🕓", "🕔", "🕕", "🕖", "🕗", "🕘", "🕙", "🕚", "🕛")
    }

    case object Bounce extends SpinnerStyle {
      val frames = Array("⠁", "⠂", "⠄", "⠂")
    }

    case object Earth extends SpinnerStyle {
      val frames = Array("🌍", "🌎", "🌏")
    }

    case object Moon extends SpinnerStyle {
      val frames = Array("🌑", "🌒", "🌓", "🌔", "🌕", "🌖", "🌗", "🌘")
    }

    case object Grow extends SpinnerStyle {
      val frames = Array("▏", "▎", "▍", "▌", "▋", "▊", "▉", "█", "▉", "▊", "▋", "▌", "▍", "▎")
    }

    case object Arrow extends SpinnerStyle {
      val frames = Array("←", "↖", "↑", "↗", "→", "↘", "↓", "↙")
    }

  }

  final case class Columns[+M](elements: Seq[View[M]], spacing: Int = 2) extends Container[M] {

    override def draw(room: Room): Drawn[M] = {
      if (elements.isEmpty) return Drawn("")

      sideBySide(elements.map(_.draw(room.unsized)).toIndexedSeq, spacing)
    }

  }

  final case class Chart(
      data: Seq[(Element, Double)],
      maxWidth: Int = Dimensions.DEFAULT_CHART_WIDTH
  ) extends Element {

    def render: String = {
      if (data.isEmpty) return "No data"

      val maxValue = data.map(_._2).max
      val scale = maxWidth.toDouble / maxValue

      data
        .map { case (labelElement, value) =>
          val label = flattenToSingleLine(labelElement)
          val barLength = (value * scale).toInt
          val bar = "█" * barLength
          val strippedLabel = stripAnsiCodes(label)
          val visibleLabelLength = strippedLabel.length
          val truncatedLabel =
            if (visibleLabelLength <= Dimensions.CHART_LABEL_MAX_WIDTH) label
            else strippedLabel.take(Dimensions.CHART_LABEL_MAX_WIDTH)
          val padding = " " * (Dimensions.CHART_LABEL_SPACING - math.min(
            visibleLabelLength,
            Dimensions.CHART_LABEL_MAX_WIDTH
          ))
          s"$truncatedLabel$padding │$bar $value"
        }
        .mkString("\n")
    }

  }

  final case class Series(
      points: Seq[(Double, Double)],
      label: String = "",
      seriesColor: Color = Color.NoColor
  ) {
    def color(c: Color): Series = copy(seriesColor = c)
  }

  final case class Plot(
      series: Seq[Series],
      plotWidth: Int = 60,
      plotHeight: Int = 20,
      showAxes: Boolean = true,
      showOrigin: Boolean = true
  ) extends Element {

    def render: String = {
      if (series.isEmpty || series.forall(_.points.isEmpty)) return "No data"

      val allPoints = series.flatMap(_.points)
      val xMin = allPoints.map(_._1).min
      val xMax = allPoints.map(_._1).max
      val yMin = allPoints.map(_._2).min
      val yMax = allPoints.map(_._2).max

      val pixelWidth = plotWidth * 2
      val pixelHeight = plotHeight * 4
      val xRange = if (xMax == xMin) 1.0 else xMax - xMin
      val yRange = if (yMax == yMin) 1.0 else yMax - yMin

      val grid = Array.fill(plotHeight, plotWidth)(0)
      val seriesGrid = Array.fill(plotHeight, plotWidth)(-1)
      val dotCount = Array.fill(plotHeight, plotWidth, series.length)(0)

      for {
        (s, seriesIdx) <- series.zipWithIndex
        (x, y) <- s.points
      } {
        val px = ((x - xMin) / xRange * (pixelWidth - 1)).toInt.max(0).min(pixelWidth - 1)
        /* y grows up, rows down */
        val py =
          ((yMax - y) / yRange * (pixelHeight - 1)).toInt.max(0).min(pixelHeight - 1)
        val cellX = px / 2
        val cellY = py / 4
        val dotX = px % 2
        val dotY = py % 4
        grid(cellY)(cellX) |= Glyphs.BRAILLE_DOTS(dotY)(dotX)
        dotCount(cellY)(cellX)(seriesIdx) += 1
      }

      /* the axes through 0, where 0 is in range */
      if (showOrigin) {
        if (yMin < 0 && yMax > 0) {
          val py = ((yMax - 0) / yRange * (pixelHeight - 1)).toInt
          val cellY = py / 4
          val dotY = py % 4
          if (cellY >= 0 && cellY < plotHeight) {
            for (px <- 0 until pixelWidth) {
              val cellX = px / 2
              val dotX = px % 2
              grid(cellY)(cellX) |= Glyphs.BRAILLE_DOTS(dotY)(dotX)
            }
          }
        }
        if (xMin < 0 && xMax > 0) {
          val px = ((0 - xMin) / xRange * (pixelWidth - 1)).toInt
          val cellX = px / 2
          val dotX = px % 2
          if (cellX >= 0 && cellX < plotWidth) {
            for (py <- 0 until pixelHeight) {
              val cellY = py / 4
              val dotY = py % 4
              grid(cellY)(cellX) |= Glyphs.BRAILLE_DOTS(dotY)(dotX)
            }
          }
        }
      }

      /* a cell takes the colour of the series with the most dots in it */
      for {
        y <- 0 until plotHeight
        x <- 0 until plotWidth
      } {
        val counts = dotCount(y)(x)
        if (counts.exists(_ > 0)) {
          seriesGrid(y)(x) = counts.zipWithIndex.maxBy(_._1)._2
        }
      }

      /* Braille: U+2800 + bits */
      val plotLines = grid.zip(seriesGrid).map { case (row, seriesIndices) =>
        row.zip(seriesIndices).map { case (bits, seriesIdx) =>
          val ch = (0x2800 + bits).toChar.toString
          if (seriesIdx < 0) ch
          else {
            val s = series(seriesIdx)
            if (s.seriesColor == Color.NoColor) ch else wrapAnsi(s.seriesColor, ch)
          }
        }.mkString
      }

      if (showAxes) {
        val yMaxStr = formatNum(yMax)
        val yMinStr = formatNum(yMin)
        val xMinStr = formatNum(xMin)
        val xMaxStr = formatNum(xMax)
        val labelWidth = math.max(yMaxStr.length, yMinStr.length)
        val pad = " " * labelWidth

        val firstLine = yMaxStr.reverse.padTo(labelWidth, ' ').reverse + " ┤" + plotLines.head
        val middleLines = plotLines.slice(1, plotLines.length - 1).map(l => pad + " │" + l)
        val lastPlotLine = yMinStr.reverse.padTo(labelWidth, ' ').reverse + " ┤" + plotLines.last
        val axisLine = pad + " └" + "─" * plotWidth
        val xLabelLine = " " * (labelWidth + 2) + xMinStr +
          " " * (plotWidth - xMinStr.length - xMaxStr.length) + xMaxStr

        val labelsWithContent = series.filter(_.label.nonEmpty)
        val legend = if (labelsWithContent.length > 1) {
          val legendStr = labelsWithContent.map { s =>
            val marker = if (s.seriesColor == Color.NoColor) "─" else wrapAnsi(s.seriesColor, "─")
            s"$marker ${s.label}"
          }.mkString("  ")
          Seq(" " * (labelWidth + 2) + legendStr)
        } else Seq.empty

        (Seq(firstLine) ++ middleLines ++ Seq(lastPlotLine, axisLine, xLabelLine) ++ legend)
          .mkString("\n")
      } else {
        plotLines.mkString("\n")
      }
    }

    private def formatNum(d: Double): String = {
      val v = if (d == 0.0) 0.0 else d /* -0.0 would show as -0 */
      if (v == v.toLong) v.toLong.toString
      else f"$v%.1f"
    }

  }

  def plot(
      width: Int = 60,
      height: Int = 20,
      showAxes: Boolean = true,
      showOrigin: Boolean = true
  )(series: Series*): Plot =
    Plot(series, width, height, showAxes, showOrigin)

  final case class Slice(
      value: Double,
      label: String = "",
      sliceColor: Option[Color] = None
  ) {
    def color(c: Color): Slice = copy(sliceColor = Some(c))
  }

  final case class Pie(
      slices: Seq[Slice],
      pieWidth: Int = 40,
      pieHeight: Int = 12,
      showLegend: Boolean = true
  ) extends Element {

    def render: String = {
      if (slices.isEmpty || slices.forall(_.value <= 0)) return "No data"

      val total = slices.map(_.value).sum
      val pixelWidth = pieWidth * 2
      val pixelHeight = pieHeight * 4

      val centerX = pixelWidth / 2.0
      val centerY = pixelHeight / 2.0
      val radius = math.min(centerX, centerY * 1.5) - 1

      val coloredSlices = slices.zipWithIndex.map { case (s, i) =>
        (s, s.sliceColor.getOrElse(Palette.DEFAULT_COLORS(i % Palette.DEFAULT_COLORS.length)))
      }

      val angleRanges = {
        val angles = coloredSlices.map { case (s, _) => (s.value / total) * 2 * math.Pi }
        val cumulative = angles.scanLeft(0.0)(_ + _)
        coloredSlices.zip(cumulative.zip(cumulative.tail)).map {
          case ((_, c), (start, end)) => (start, end, c)
        }
      }

      val grid = Array.fill(pieHeight, pieWidth)(0)
      val sliceCount = Array.fill(pieHeight, pieWidth, slices.length)(0)

      /* dy scaled so the pie comes out round */
      for {
        py <- 0 until pixelHeight
        px <- 0 until pixelWidth
      } {
        val dx = px - centerX
        val dy = (py - centerY) * 1.5
        val dist = math.sqrt(dx * dx + dy * dy)

        if (dist <= radius) {
          var angle = math.atan2(dy, dx)
          if (angle < 0) angle += 2 * math.Pi

          val sliceIdx = angleRanges.indexWhere { case (start, end, _) =>
            angle >= start && angle < end
          }

          val cellX = px / 2
          val cellY = py / 4
          val dotX = px % 2
          val dotY = py % 4
          grid(cellY)(cellX) |= Glyphs.BRAILLE_DOTS(dotY)(dotX)
          if (sliceIdx >= 0) sliceCount(cellY)(cellX)(sliceIdx) += 1
        }
      }

      /* a cell takes the colour of the slice with the most dots in it */
      val colorGrid = Array.tabulate(pieHeight, pieWidth) { (y, x) =>
        val counts = sliceCount(y)(x)
        if (counts.exists(_ > 0)) {
          val maxIdx = counts.zipWithIndex.maxBy(_._1)._2
          coloredSlices(maxIdx)._2
        } else Color.NoColor
      }

      /* Braille: U+2800 + bits */
      val pieLines = grid.zip(colorGrid).map { case (row, colors) =>
        row.zip(colors).map { case (bits, c) =>
          val ch = (0x2800 + bits).toChar.toString
          if (c == Color.NoColor) ch else wrapAnsi(c, ch)
        }.mkString
      }

      if (showLegend && slices.exists(_.label.nonEmpty)) {
        val legend = coloredSlices.filter(_._1.label.nonEmpty).map { case (s, c) =>
          val pct = (s.value / total * 100).toInt
          val marker = wrapAnsi(c, "●")
          s"$marker ${s.label} ($pct%)"
        }
        (pieLines ++ ("" +: legend)).mkString("\n")
      } else {
        pieLines.mkString("\n")
      }
    }
  }

  def pie(width: Int = 40, height: Int = 12, showLegend: Boolean = true)(slices: Slice*): Pie =
    Pie(slices, width, height, showLegend)

  final case class Bar(
      value: Double,
      label: String = "",
      barColor: Option[Color] = None
  ) {
    def color(c: Color): Bar = copy(barColor = Some(c))
  }

  final case class BarChart(
      bars: Seq[Bar],
      chartWidth: Int = 40,
      chartHeight: Int = 10,
      showLabels: Boolean = true,
      showAxis: Boolean = true
  ) extends Element {

    def render: String = {
      if (bars.isEmpty) return "No data"

      val maxVal = bars.map(_.value).max
      if (maxVal <= 0) return "No data"

      val numBars = bars.length
      val axisWidth = if (showAxis) maxVal.toInt.toString.length + 2 else 0
      val availableWidth = chartWidth - axisWidth
      val barWidth = math.max(1, (availableWidth - numBars + 1) / numBars)

      val coloredBars = bars.zipWithIndex.map { case (b, i) =>
        (b, b.barColor.getOrElse(Palette.DEFAULT_COLORS(i % Palette.DEFAULT_COLORS.length)))
      }

      val rows = (0 until chartHeight).map { row =>
        val threshold = (chartHeight - row - 1).toDouble / chartHeight
        val nextThreshold = (chartHeight - row).toDouble / chartHeight

        val axisLabel = if (showAxis) {
          val tickValue = maxVal * (chartHeight - row).toDouble / chartHeight
          val tickStr =
            if (tickValue == tickValue.toLong) tickValue.toLong.toString else f"$tickValue%.0f"
          tickStr.reverse.padTo(axisWidth - 1, ' ').reverse + "┤"
        } else ""

        val barsStr = coloredBars.zipWithIndex.map { case ((b, c), i) =>
          val normalized = b.value / maxVal
          val barStr = if (normalized >= nextThreshold) {
            "█" * barWidth
          } else if (normalized > threshold) {
            val frac = (normalized - threshold) / (1.0 / chartHeight)
            val blockIdx = math.min(8, math.max(1, (frac * 8).toInt))
            Glyphs.BLOCK_CHARS(blockIdx).toString * barWidth
          } else {
            " " * barWidth
          }
          val sep = if (i < numBars - 1) " " else ""
          wrapAnsi(c, barStr) + sep
        }.mkString

        axisLabel + barsStr
      }

      val labelRow = if (showLabels && bars.exists(_.label.nonEmpty)) {
        val prefix = if (showAxis) " " * axisWidth else ""
        Some(prefix + coloredBars.map { case (b, _) =>
          val lbl = b.label.take(barWidth)
          val pad = barWidth - lbl.length
          val left = pad / 2
          val right = pad - left
          " " * left + lbl + " " * right
        }.mkString(" "))
      } else None

      (rows ++ labelRow).mkString("\n")
    }
  }

  def bar(width: Int = 40, height: Int = 10, showLabels: Boolean = true)(bars: Bar*): BarChart =
    BarChart(bars, width, height, showLabels)

  final case class StackedBar(
      segments: Seq[Bar],
      label: String = ""
  )

  final case class StackedBarChart(
      bars: Seq[StackedBar],
      chartWidth: Int = 40,
      chartHeight: Int = 10,
      showLabels: Boolean = true,
      showLegend: Boolean = true,
      showAxis: Boolean = true
  ) extends Element {

    def render: String = {
      if (bars.isEmpty) return "No data"

      val maxVal = bars.map(_.segments.map(_.value).sum).max
      if (maxVal <= 0) return "No data"

      val numBars = bars.length
      val axisWidth = if (showAxis) maxVal.toInt.toString.length + 2 else 0
      val availableWidth = chartWidth - axisWidth
      val barWidth = math.max(1, (availableWidth - numBars + 1) / numBars)

      val allSegments = bars.flatMap(_.segments).filter(_.label.nonEmpty)
      val uniqueLabels = allSegments.map(_.label).distinct
      val labelColors = uniqueLabels.zipWithIndex.map { case (lbl, i) =>
        lbl -> Palette.DEFAULT_COLORS(i % Palette.DEFAULT_COLORS.length)
      }.toMap

      val totalPixelHeight = chartHeight * 8
      val barSegments = bars.map { stackedBar =>
        val values = stackedBar.segments.map(_.value)
        val cumulative = values.scanLeft(0.0)(_ + _)
        stackedBar.segments.zip(cumulative.zip(cumulative.tail)).map {
          case (seg, (startVal, endVal)) =>
            val start = (startVal / maxVal * totalPixelHeight).toInt
            val end = (endVal / maxVal * totalPixelHeight).toInt
            val c = seg.barColor.getOrElse(
              if (seg.label.nonEmpty) labelColors.getOrElse(seg.label, Color.Blue)
              else Color.Blue
            )
            (start, end, c)
        }
      }

      val rows = (0 until chartHeight).map { row =>
        val rowPixelBottom = (chartHeight - row - 1) * 8
        val rowPixelTop = (chartHeight - row) * 8

        val axisLabel = if (showAxis) {
          val tickValue = maxVal * (chartHeight - row).toDouble / chartHeight
          val tickStr =
            if (tickValue == tickValue.toLong) tickValue.toLong.toString else f"$tickValue%.0f"
          tickStr.reverse.padTo(axisWidth - 1, ' ').reverse + "┤"
        } else ""

        val barsStr = barSegments.zipWithIndex.map { case (segs, i) =>
          var filledEighths = 0
          var topColor: Color = Color.NoColor

          for (eighth <- 0 until 8) {
            val pixelY = rowPixelBottom + eighth
            segs.find { case (start, end, _) => pixelY >= start && pixelY < end } match {
              case Some((_, _, c)) =>
                filledEighths += 1
                topColor = c
              case None =>
            }
          }

          val barStr = if (filledEighths == 0) {
            " " * barWidth
          } else if (filledEighths == 8) {
            wrapAnsi(topColor, "█" * barWidth)
          } else {
            wrapAnsi(topColor, Glyphs.BLOCK_CHARS(filledEighths).toString * barWidth)
          }

          val sep = if (i < numBars - 1) " " else ""
          barStr + sep
        }.mkString

        axisLabel + barsStr
      }

      val labelRow = if (showLabels && bars.exists(_.label.nonEmpty)) {
        val prefix = if (showAxis) " " * axisWidth else ""
        Some(prefix + bars.map { b =>
          val lbl = b.label.take(barWidth)
          val pad = barWidth - lbl.length
          val left = pad / 2
          val right = pad - left
          " " * left + lbl + " " * right
        }.mkString(" "))
      } else None

      val legend = if (showLegend && uniqueLabels.nonEmpty) {
        Some(uniqueLabels.map { lbl =>
          val c = labelColors(lbl)
          s"${wrapAnsi(c, "█")} $lbl"
        }.mkString("  "))
      } else None

      (rows ++ labelRow ++ Seq("") ++ legend).mkString("\n")
    }
  }

  def stackedBar(
      width: Int = 40,
      height: Int = 10,
      showLabels: Boolean = true,
      showLegend: Boolean = true
  )(
      bars: StackedBar*
  ): StackedBarChart =
    StackedBarChart(bars, width, height, showLabels, showLegend)

  final case class Sparkline(values: Seq[Double], sparkColor: Color = Color.NoColor)
      extends Element {
    def render: String = {
      if (values.isEmpty) return ""
      val (lo, hi) = (values.min, values.max)
      val range = if (hi == lo) 1.0 else hi - lo
      val result = values.map { v =>
        Glyphs.BLOCK_CHARS(math.min(7, ((v - lo) / range * 8).toInt) + 1)
      }.mkString
      if (sparkColor == Color.NoColor) result else wrapAnsi(sparkColor, result)
    }
  }

  def sparkline(values: Seq[Double]): Sparkline = Sparkline(values)

  final case class BoxData(
      label: String,
      min: Double,
      q1: Double,
      median: Double,
      q3: Double,
      max: Double,
      boxColor: Option[Color] = None
  ) {
    def color(c: Color): BoxData = copy(boxColor = Some(c))
  }

  final case class BoxPlot(boxes: Seq[BoxData], plotHeight: Int = 15, showLabels: Boolean = true)
      extends Element {
    def render: String = {
      if (boxes.isEmpty) return "No data"

      val (lo, hi) = (boxes.map(_.min).min, boxes.map(_.max).max)
      val range = if (hi == lo) 1.0 else hi - lo
      def scale(v: Double): Int = ((v - lo) / range * (plotHeight - 1)).toInt

      val boxWidth = 5
      val spacing = 2
      val colored = boxes.zipWithIndex.map { case (b, i) =>
        (b, b.boxColor.getOrElse(Palette.DEFAULT_COLORS(i % Palette.DEFAULT_COLORS.length)))
      }

      val rows = (0 until plotHeight).reverse.map { row =>
        colored.map { case (b, c) =>
          val (rMin, rQ1, rMed, rQ3, rMax) =
            (scale(b.min), scale(b.q1), scale(b.median), scale(b.q3), scale(b.max))
          val cell =
            if (row == rMax) " ─┬─ "
            else if (row == rMin) " ─┴─ "
            else if (row > rQ3 && row < rMax) "  │  "
            else if (row > rMin && row < rQ1) "  │  "
            else if (row == rQ3) "┌───┐"
            else if (row == rQ1) "└───┘"
            else if (row > rQ1 && row < rQ3) { if (row == rMed) "├───┤" else "│   │" }
            else "     "
          if (c == Color.NoColor) cell else wrapAnsi(c, cell)
        }.mkString(" " * spacing)
      }

      val (lblTop, lblBot) = (f"$hi%.0f", f"$lo%.0f")
      val lblW = math.max(lblTop.length, lblBot.length)

      val labelRow = if (showLabels) Some(colored.map { case (b, _) =>
        val lbl = b.label.take(boxWidth)
        val pad = boxWidth - lbl.length
        " " * (pad / 2) + lbl + " " * (pad - pad / 2)
      }.mkString(" " * spacing))
      else None

      val axisRows = rows.zipWithIndex.map { case (row, i) =>
        val axis = if (i == 0) lblTop else if (i == plotHeight - 1) lblBot else " " * lblW
        axis.reverse.padTo(lblW, ' ').reverse + " │" + row
      }

      (axisRows ++ labelRow).mkString("\n")
    }
  }

  def boxPlot(height: Int = 15)(boxes: BoxData*): BoxPlot = BoxPlot(boxes, height)

  final case class Histogram(
      data: Seq[Double],
      bins: Int = 10,
      histWidth: Int = 40,
      histHeight: Int = 10
  ) extends Element {
    def render: String = {
      if (data.isEmpty) return "No data"

      val (lo, hi) = (data.min, data.max)
      val range = if (hi == lo) 1.0 else hi - lo
      val binW = range / bins
      val counts = (0 until bins).map { b =>
        data.count { v =>
          val idx = math.min(bins - 1, ((v - lo) / binW).toInt)
          idx == b
        }
      }
      val maxCount = counts.max.toDouble
      val barW = math.max(1, histWidth / bins)

      val rows = (0 until histHeight).reverse.map { row =>
        val thresh = ((row + 1).toDouble / histHeight) * maxCount
        counts.map(c => if (c >= thresh) "█" * barW else " " * barW).mkString
      }

      val w = barW * bins
      val axis = "─" * w
      val loS = f"$lo%.1f"
      val hiS = f"$hi%.1f"
      val labels = loS + " " * (w - loS.length - hiS.length).max(1) + hiS
      (rows :+ axis :+ labels).mkString("\n")
    }
  }

  def histogram(data: Seq[Double], bins: Int = 10): Histogram = Histogram(data, bins)

  final case class HeatmapData(
      rows: Seq[Seq[Double]],
      rowLabels: Seq[String] = Seq.empty,
      colLabels: Seq[String] = Seq.empty
  )

  final case class Heatmap(
      data: HeatmapData,
      cellWidth: Int = 2,
      cellHeight: Int = 1,
      showLegend: Boolean = true
  ) extends Element {
    private def colorCode(n: Double): Int = {
      val t = math.max(0.0, math.min(1.0, n))
      if (t < 0.25) (21 + (51 - 21) * t / 0.25).toInt
      else if (t < 0.5) (51 + (46 - 51) * (t - 0.25) / 0.25).toInt
      else if (t < 0.75) (46 + (226 - 46) * (t - 0.5) / 0.25).toInt
      else (226 + (196 - 226) * (t - 0.75) / 0.25).toInt
    }
    private def bg(code: Int): String = Ansi.sgr(s"48;5;$code")
    private val rst = Ansi.RESET

    def render: String = {
      val rows = data.rows
      if (rows.isEmpty) return "No data"

      val all = rows.flatten
      val (lo, hi) = (all.min, all.max)
      val range = if (hi == lo) 1.0 else hi - lo
      val (nCols, nRows) = (rows.map(_.length).max, rows.length)

      val yLbls = if (data.rowLabels.nonEmpty) data.rowLabels else (0 until nRows).map(_.toString)
      val yW = yLbls.map(_.length).max + 1
      val xLbls = if (data.colLabels.nonEmpty) data.colLabels else (0 until nCols).map(_.toString)

      val header =
        " " * yW + xLbls.map(l => l.take(cellWidth).reverse.padTo(cellWidth, ' ').reverse).mkString
      val heatRows = rows.zipWithIndex.flatMap { case (row, ri) =>
        val yLbl = if (ri < yLbls.length) yLbls(ri).padTo(yW, ' ') else " " * yW
        val cells =
          row.map(v => s"${bg(colorCode((v - lo) / range))}${" " * cellWidth}$rst").mkString
        (0 until cellHeight).map(h => if (h == 0) yLbl + cells else " " * yW + cells)
      }
      val legend = if (showLegend) {
        val bar = (0 until 20).map(i => s"${bg(colorCode(i / 19.0))} $rst").mkString
        Seq("", f"$lo%.1f $bar $hi%.1f")
      } else Seq.empty

      (Seq(header) ++ heatRows ++ legend).mkString("\n")
    }
  }

  def heatmap(rows: Seq[Seq[Double]]): Heatmap = Heatmap(HeatmapData(rows))
  def heatmap(data: HeatmapData): Heatmap = Heatmap(data)

  final case class Banner[+M](content: View[M], borderStyle: Border = Border.Double)
      extends Container[M] {
    override private[layoutz] def withBorder(border: Border): Banner[M] =
      copy(borderStyle = border)

    override def draw(room: Room): Drawn[M] = {
      val d = content.draw(room.unsized)
      val totalWidth = d.width + Dimensions.BOX_INNER_PADDING

      val (tl, tr, bl, br) =
        (borderStyle.topLeft, borderStyle.topRight, borderStyle.bottomLeft, borderStyle.bottomRight)
      val (ht, hb, vl, vr) =
        (borderStyle.hTop, borderStyle.hBottom, borderStyle.vLeft, borderStyle.vRight)

      val across = totalWidth - Dimensions.BOX_BORDER_WIDTH
      framed(
        d,
        d.lineCount,
        d.lineCount,
        d.width,
        Seq(tl -> 1, ht -> across, tr -> 1),
        s"$vl ",
        s" $vr",
        Seq(bl -> 1, hb -> across, br -> 1),
        moveHits(d.hits, 1, realLength(vl) + 1)
      )
    }

  }

  sealed trait Border {

    def chars: (
        String,
        String,
        String,
        String,
        String,
        String
    ) // TL, TR, BL, BR, H, V

    /* Overridden where the sides differ, as half-block's do */
    def topLeft: String = chars._1
    def topRight: String = chars._2
    def bottomLeft: String = chars._3
    def bottomRight: String = chars._4
    def hTop: String = chars._5
    def hBottom: String = chars._5
    def vLeft: String = chars._6
    def vRight: String = chars._6

    def apply[T](element: T)(implicit ev: HasBorder[T]): T =
      ev.setBorder(element, this)

  }

  object Border {

    case object None extends Border {
      val chars = (" ", " ", " ", " ", " ", " ")
    }

    case object Single extends Border {
      val chars = ("┌", "┐", "└", "┘", "─", "│")
    }

    case object Double extends Border {
      val chars = ("╔", "╗", "╚", "╝", "═", "║")
    }

    case object Thick extends Border {
      val chars = ("┏", "┓", "┗", "┛", "━", "┃")
    }

    case object Round extends Border {
      val chars = ("╭", "╮", "╰", "╯", "─", "│")
    }

    case object Ascii extends Border {
      val chars = ("+", "+", "+", "+", "-", "|")
    }

    case object Block extends Border {
      val chars = ("█", "█", "█", "█", "█", "█")
    }

    case object Dashed extends Border {
      val chars = ("┌", "┐", "└", "┘", "╌", "╎")
    }

    case object Dotted extends Border {
      val chars = ("┌", "┐", "└", "┘", "┈", "┊")
    }

    case object InnerHalfBlock extends Border {
      val chars = ("▗", "▖", "▝", "▘", "▄", "▐")
      override def hBottom: String = "▀"
      override def vRight: String = "▌"
    }

    case object OuterHalfBlock extends Border {
      val chars = ("▛", "▜", "▙", "▟", "▀", "▌")
      override def hBottom: String = "▄"
      override def vRight: String = "▐"
    }

    case object Markdown extends Border {
      val chars = ("|", "|", "|", "|", "-", "|")
    }

    final case class Custom(
        corner: String,
        horizontal: String,
        vertical: String
    ) extends Border {
      val chars = (corner, corner, corner, corner, horizontal, vertical)
    }

  }

  /* Older names for Border */
  type BannerStyle = Border
  type BorderStyle = Border

  object BannerStyle {
    val None = Border.None
    val Single = Border.Single
    val Double = Border.Double
    val Thick = Border.Thick
    val Round = Border.Round
    val Ascii = Border.Ascii
    val Block = Border.Block
    val Dashed = Border.Dashed
    val Dotted = Border.Dotted
    val InnerHalfBlock = Border.InnerHalfBlock
    val OuterHalfBlock = Border.OuterHalfBlock
    val Markdown = Border.Markdown
  }

  object BorderStyle {
    val None = Border.None
    val Single = Border.Single
    val Double = Border.Double
    val Thick = Border.Thick
    val Round = Border.Round
    val Ascii = Border.Ascii
    val Block = Border.Block
    val Dashed = Border.Dashed
    val Dotted = Border.Dotted
    val InnerHalfBlock = Border.InnerHalfBlock
    val OuterHalfBlock = Border.OuterHalfBlock
    val Markdown = Border.Markdown
  }

  trait HasBorder[T] {
    def setBorder(element: T, newStyle: Border): T
  }

  object HasBorder {
    def apply[T](implicit ev: HasBorder[T]): HasBorder[T] = ev

    implicit def tableBorder[M]: HasBorder[Table[M]] = _.withBorder(_)
    implicit def statusCardBorder[M]: HasBorder[StatusCard[M]] = _.withBorder(_)
    implicit def boxBorder[M]: HasBorder[Box[M]] = _.withBorder(_)
    implicit def bannerBorder[M]: HasBorder[Banner[M]] = _.withBorder(_)
    implicit def styledBorder[M]: HasBorder[Styled[M]] = _.withBorder(_)
    implicit def coloredBorder[M]: HasBorder[Colored[M]] = _.withBorder(_)
    implicit def bgColoredBorder[M]: HasBorder[BgColored[M]] = _.withBorder(_)
    implicit def fillBorder[M]: HasBorder[Fill[M]] = _.withBorder(_)
    implicit def fixedBorder[M]: HasBorder[Fixed[M]] = _.withBorder(_)
    implicit def viewBorder[M]: HasBorder[View[M]] = _.withBorder(_)
  }

  implicit class BorderOps[T](val element: T) extends AnyVal {

    def border(style: Border)(implicit ev: HasBorder[T]): T =
      ev.setBorder(element, style)

  }

  final case class Box[+M](
      title: String = "",
      elements: Seq[View[M]],
      borderStyle: Border = Border.Single
  ) extends Container[M] {
    override private[layoutz] def withBorder(border: Border): Box[M] =
      copy(borderStyle = border)

    override def draw(room: Room): Drawn[M] = {
      /* Under `fill` the inside is the room less the border, and what doesn't fit it is cut so the
       * border stays whole */
      val inner = room
        .within(room.widthToFill, room.heightToFill)
        .shrink(Dimensions.BOX_INNER_PADDING, Dimensions.BOX_BORDER_HEIGHT)
      val content =
        if (elements.length == 1) elements.head else Layout(elements)
      val drawn = Sizing.crop(inner.width, inner.height, content.draw(inner))
      val lines = drawn.lineCount
      val rows = math.max(lines, inner.height.getOrElse(0))
      val contentWidth = drawn.width
      val titleWidth =
        if (title.nonEmpty) title.length + Dimensions.MIN_CONTENT_PADDING else 0
      val innerWidth = inner.width.getOrElse(contentWidth max titleWidth)
      val shownTitle =
        if (titleWidth <= innerWidth) title
        else if (innerWidth <= Dimensions.MIN_CONTENT_PADDING) ""
        else title.take(innerWidth - Dimensions.MIN_CONTENT_PADDING - 1) + "…"
      val totalWidth = innerWidth + Dimensions.BOX_INNER_PADDING

      val (tl, tr, bl, br) =
        (borderStyle.topLeft, borderStyle.topRight, borderStyle.bottomLeft, borderStyle.bottomRight)
      val (ht, hb, vl, vr) =
        (borderStyle.hTop, borderStyle.hBottom, borderStyle.vLeft, borderStyle.vRight)

      val across = totalWidth - Dimensions.BOX_BORDER_WIDTH
      val top =
        if (shownTitle.isEmpty) Seq(tl -> 1, ht -> across, tr -> 1)
        else {
          val titlePadding = across - shownTitle.length
          val leftPad = titlePadding / 2
          Seq(tl -> 1, ht -> leftPad, shownTitle -> 1, ht -> (titlePadding - leftPad), tr -> 1)
        }

      framed(
        drawn,
        lines,
        rows,
        innerWidth,
        top,
        s"$vl ",
        s" $vr",
        Seq(bl -> 1, hb -> across, br -> 1),
        moveHits(drawn.hits, 1, realLength(vl) + 1)
      )
    }

  }

  final case class Section[+M](
      title: String,
      content: View[M],
      glyph: String = "=",
      flankingChars: Int = 3
  ) extends Container[M] {

    override def draw(room: Room): Drawn[M] = {
      val header = s"${glyph * flankingChars} $title ${glyph * flankingChars}"
      val top = Drawn[M](header)
      val d = content.draw(room.shrink(0, top.height))
      new Screen.Sketch(top.height + d.height)
        .place(top, 0, 0)
        .place(d, 0, top.height)
        .done(moveHits(d.hits, top.height, 0))
    }

  }

  final case class Row[+M](elements: Seq[View[M]], spacing: Int = 1) extends Container[M] {

    def gap(columns: Int): Row[M] = copy(spacing = math.max(0, columns))

    override def draw(room: Room): Drawn[M] = {
      if (elements.isEmpty) return Drawn("")

      val gaps = (elements.length - 1) * spacing
      val drawn = Sizing
        .share(elements, Axis.Across, room.width, gaps)(room.within(_, room.height))
        .toIndexedSeq
      sideBySide(drawn, spacing, trim = true)
    }

  }

  final case class RowTight[+M](elements: Seq[View[M]]) extends Container[M] {
    override def draw(room: Room): Drawn[M] = {
      val text = new StringBuilder
      val hits = List.newBuilder[(Rect, Handlers[M])]
      elements.foreach { e =>
        val d = e.draw(room.unsized)
        val soFar = text.toString
        val top = soFar.count(_ == '\n')
        val left = realLength(soFar.substring(soFar.lastIndexOf('\n') + 1))
        /* only the element's first line follows what came before it */
        hits ++= moveHitsByLine(d.hits, top, line => if (line == 0) left else 0)
        text ++= d.text
      }
      Drawn(text.toString, hits.result())
    }
  }

  /** Tree structure GADT for hierarchical data visualization. Supports both branch nodes (with
    * children) and leaf nodes (terminals).
    */
  sealed trait TreeNode extends Element

  final case class TreeBranch(name: String, children: Seq[TreeNode])
      extends TreeNode {
    def render: String = TreeRenderer.renderRoot(this)

    def renderAsChild(prefix: String, isLast: Boolean): String =
      TreeRenderer.render(this, prefix, isLast)

  }

  final case class TreeLeaf(name: String) extends TreeNode {
    def render: String = name
  }

  private object TreeRenderer {

    def renderRoot(node: TreeBranch): String = {
      val rootLine = node.name
      if (node.children.isEmpty) {
        rootLine
      } else {
        val childLines = node.children.zipWithIndex.map { case (child, index) =>
          val isLastChild = index == node.children.length - 1
          render(child, "", isLastChild)
        }
        (rootLine +: childLines).mkString("\n")
      }
    }

    def render(node: TreeNode, prefix: String, isLast: Boolean): String =
      node match {
        case TreeLeaf(name) =>
          val connector =
            if (isLast) Glyphs.TREE_LAST_BRANCH else Glyphs.TREE_BRANCH
          s"$prefix$connector $name"

        case TreeBuilder(name) =>
          val connector =
            if (isLast) Glyphs.TREE_LAST_BRANCH else Glyphs.TREE_BRANCH
          s"$prefix$connector $name"

        case TreeBranch(name, children) =>
          val connector =
            if (isLast) Glyphs.TREE_LAST_BRANCH else Glyphs.TREE_BRANCH
          val nodeLine = s"$prefix$connector $name/"

          if (children.isEmpty) {
            nodeLine
          } else {
            val childPrefix = prefix + (
              if (isLast) Glyphs.TREE_INDENT
              else s"${Glyphs.TREE_VERTICAL}   "
            )
            val childLines = children.zipWithIndex.map { case (child, index) =>
              val isLastChild = index == children.length - 1
              render(child, childPrefix, isLastChild)
            }
            (nodeLine +: childLines).mkString("\n")
          }
      }

  }

  final case class Layout[+M](elements: Seq[View[M]]) extends Container[M] {

    override def draw(room: Room): Drawn[M] = {
      val drawn = Sizing.share(elements, Axis.Down, room.height, 0)(room.within(room.width, _))

      /* auto-centred children centre in the room this stack fills, else in its widest child */
      if (!elements.exists(_.isInstanceOf[AutoCentered[_]])) stackDrawn(drawn)
      else {
        val layoutWidth = room.widthToFill.getOrElse {
          if (drawn.nonEmpty) drawn.map(_.width).max else Dimensions.DEFAULT_RULE_WIDTH
        }
        stackDrawn(elements.zip(drawn).map {
          case (_: AutoCentered[_], d) => centerDrawn(d, layoutWidth)
          case (_, d)                  => d
        })
      }
    }

  }

  final case class Overlay[+M](base: View[M], top: View[M]) extends Container[M] {

    override def draw(room: Room): Drawn[M] = {
      val b = base.draw(room)
      val t = Sizing.crop(Some(b.width), Some(b.height), top.draw(room.unsized))
      val dy = math.max(0, (b.height - t.height) / 2)
      val dx = math.max(0, (b.width - t.width) / 2)
      /* the top's rows, padded to its width, over the base's, padded to the base's */
      val covered = math.max(0, math.min(t.height, b.height - dy))
      val s = new Screen.Sketch(b.height).place(b, 0, 0)
      (dy until dy + covered).foreach(i => s.blank(b.widths(i), i, b.width - b.widths(i)))
      s.place(t, dx, dy, count = covered, padTo = t.width, padRows = covered)
        .done(b.hits ++ moveHits(t.hits, dy, dx))
    }
  }

  /* Draw `top` centred over `base`, for popups and dialogs. Where it covers the base, its
   * handlers come first */
  def overlay[M](base: View[M], top: View[M]): Overlay[M] = Overlay(base, top)

  /** Create a vertical layout of elements.
    *
    * @param elements
    *   the elements to arrange vertically
    * @return
    *   a Layout containing all elements stacked vertically
    */
  def vstack[M](elements: View[M]*): Layout[M] = Layout(elements)

  @deprecated("Use vstack instead", "1.0.0")
  def layout[M](elements: View[M]*): Layout[M] = vstack(elements: _*)

  /** Create a titled section with default separator (=).
    *
    * @param title
    *   the section title
    * @param content
    *   the section content
    * @return
    *   a Section with title header and content
    */
  def section[M](title: String)(content: View[M]): Section[M] =
    Section(title, content)

  /** Create a titled section with custom separator character.
    *
    * @param title
    *   the section title
    * @param glyph
    *   the character used for the separator line
    * @param content
    *   the section content
    * @return
    *   a Section with custom separator
    */
  def section[M](title: String, glyph: String)(content: View[M]): Section[M] =
    Section(title, content, glyph)

  /** Create a titled section with custom separator and flanking character count.
    *
    * @param title
    *   the section title
    * @param glyph
    *   the character used for the separator line
    * @param flankingChars
    *   number of separator characters on each side of title
    * @param content
    *   the section content
    * @return
    *   a Section with fully customized separator
    */
  def section[M](title: String, glyph: String, flankingChars: Int)(
      content: View[M]
  ): Section[M] = Section(title, content, glyph, flankingChars)

  /** Create aligned key-value pairs.
    *
    * @param pairs
    *   tuples of (key, value) strings
    * @return
    *   a KeyValue element with aligned key-value pairs
    */
  def kv[M](pairs: (View[M], View[M])*): KeyValue[M] = KeyValue(pairs)

  implicit def stringPairToElementPair(p: (String, String)): (Element, Element) =
    (Text(p._1), Text(p._2))

  implicit def stringElementPairToElementPair[M](p: (String, View[M])): (View[M], View[M]) =
    (Text(p._1), p._2)

  implicit def elementStringPairToElementPair[M](p: (View[M], String)): (View[M], View[M]) =
    (p._1, Text(p._2))

  /** Create a table.
    *
    * @param headers
    *   sequence of header elements
    * @param rows
    *   sequence of rows, each containing a sequence of cell elements
    * @return
    *   a Table with default single-line borders (use .border() to change)
    */
  def table[M](headers: Seq[View[M]], rows: Seq[Seq[View[M]]]): Table[M] =
    Table(headers, rows, Border.Single)

  /** Create a progress bar with label.
    *
    * @param label
    *   the label element to display before the bar
    * @param progress
    *   progress value between 0.0 and 1.0
    * @return
    *   an InlineBar showing progress percentage
    */
  def inlineBar(label: Element, progress: Double): InlineBar =
    InlineBar(label, progress)

  /** Create a status card.
    *
    * @param label
    *   the card label element
    * @param content
    *   the card content element
    * @return
    *   a StatusCard with default single-line borders (use .border() to change)
    */
  def statusCard[M](label: View[M], content: View[M]): StatusCard[M] =
    StatusCard(label, content, Border.Single)

  /** Create a bordered box with optional title.
    *
    * @param title
    *   optional title to display in the top border
    * @param elements
    *   the elements to contain within the box
    * @return
    *   a Box with default single-line borders (use .border() to change)
    */
  def box[M](title: String = "")(elements: View[M]*): Box[M] =
    Box(title, elements, Border.Single)

  /** Arrange elements horizontally.
    *
    * @param elements
    *   the elements to arrange side by side
    * @return
    *   a Row with elements arranged horizontally
    */
  def row[M](elements: View[M]*): Row[M] = Row(elements)

  def button[M](label: String, msg: M): View[M] =
    Text(s" $label ").style(Style.Reverse).onClick(msg)

  /* Each element's text straight after the last's: only its first line follows on */
  def rowTight[M](elements: View[M]*): RowTight[M] = RowTight(elements)

  /* Side by side, line by line, with no gaps and no padding */
  def tightRow[M](elements: View[M]*): View[M] = new Container[M] {
    override def draw(room: Room): Drawn[M] = {
      if (elements.isEmpty) return Drawn("")
      val drawn = elements.map(_.draw(room.unsized))
      val renderedElements = drawn.map(_.text.splitLines)
      val maxHeight = renderedElements.map(_.length).max
      def lineAt(lines: Array[String], i: Int) = if (i < lines.length) lines(i) else ""

      val text = (0 until maxHeight)
        .map { lineIndex =>
          renderedElements.map(lineAt(_, lineIndex)).mkString("")
        }
        .mkString("\n")
      /* lines aren't padded, so where an element starts depends on the row */
      val hits = drawn.indices.flatMap { i =>
        val before = renderedElements.take(i)
        moveHitsByLine(drawn(i).hits, 0, line => before.map(ls => realLength(lineAt(ls, line))).sum)
      }
      Drawn(text, hits.toList)
    }
  }

  /* A leaf as it is; applied to children, a branch */
  case class TreeBuilder(name: String) extends TreeNode {
    def apply(children: TreeNode*): TreeBranch = TreeBranch(name, children)
    def render: String = name
  }

  /** Create a tree node.
    *   - tree("name") creates a leaf
    *   - tree("name")(children...) creates a branch
    *
    * @param name
    *   the name of this tree node
    * @return
    *   a TreeBuilder that acts as leaf or can create branches
    */
  def tree(name: String): TreeBuilder = TreeBuilder(name)

  def br: LineBreak.type = LineBreak

  def br(n: Int): Element =
    if (n <= 0) Text("")
    else if (n == 1) LineBreak
    else Layout(List.fill(n)(LineBreak))

  def space: Element = Text(" ")

  def space(n: Int = 1): Element =
    if (n <= 0) Text("")
    else Text(" " * n)

  final case class Padded[+M](element: View[M], padding: Int) extends Container[M] {

    override def draw(room: Room): Drawn[M] = {
      val d = element.draw(room.shrink(2 * padding, 2 * padding))
      val n = d.lineCount
      /* blank lines as wide as the first padded one */
      val w = if (n > 0) d.widths(0) + 2 * padding else 0
      val s = new Screen.Sketch(n + 2 * padding)
        .blank(0, 0, w, padding)
        .blank(0, padding, padding, n)
        .place(d, padding, padding, count = n)
      (0 until n).foreach(i => s.blank(padding + d.widths(i), padding + i, padding))
      s.blank(0, padding + n, w, padding).done(moveHits(d.hits, padding, padding))
    }

  }

  def pad[M](padding: Int)(element: View[M]): Padded[M] = Padded(element, padding)

  final case class Truncated[+M](
      element: View[M],
      maxWidth: Int,
      ellipsis: String = "..."
  ) extends Container[M] {

    override def draw(room: Room): Drawn[M] = {
      val d = element.draw(room.unsized)
      val lines = d.text.splitLines

      val text = lines
        .map { line =>
          val visibleLength = realLength(line)
          if (visibleLength <= maxWidth) line
          else {
            val truncateAt = maxWidth - ellipsis.length
            if (truncateAt <= 0) ellipsis.take(maxWidth)
            else {
              /* an escape cut through would break, so they're stripped first */
              val stripped = stripAnsiCodes(line)
              stripped.take(truncateAt) + ellipsis
            }
          }
        }
        .mkString("\n")
      /* nothing past the cut is on screen */
      val clipped = d.hits.collect {
        case (r, h) if r.left < maxWidth =>
          (r.copy(width = math.min(r.width, maxWidth - r.left)), h)
      }
      Drawn(text, clipped)
    }

  }

  def truncate[M](maxWidth: Int, ellipsis: String = "...")(
      element: View[M]
  ): Truncated[M] =
    Truncated(element, maxWidth, ellipsis)

  case object Empty extends Element {
    def render: String = ""
  }

  final case class VerticalRule(char: String = "│", lineCount: Int)
      extends Element {
    def render: String = (char + "\n") * math.max(1, lineCount - 1) + char

    override def draw(room: Room): Drawn[Nothing] =
      Drawn(room.heightToFill.fold(render)(h => copy(lineCount = h).render))
  }

  def vr(lineCount: Int, char: String = "│"): VerticalRule =
    VerticalRule(char, lineCount)

  def empty: Empty.type = Empty

  /** Create a fluent horizontal rule builder. Use .width() and .char() to customize.
    *
    * @example
    *   {{{hr.width(40).char("═")}}}
    */
  def hr: HorizontalRuleBuilder = HorizontalRuleBuilder()

  def textInput(
      label: String,
      value: String = "",
      placeholder: String = "",
      active: Boolean = false
  ): TextInput = TextInput(label, value, placeholder, active)

  def singleChoice(
      label: String,
      options: Seq[String],
      selected: Int = 0,
      active: Boolean = false
  ): SingleChoice = SingleChoice(label, options, selected, active)

  def multiChoice(
      label: String,
      options: Seq[String],
      selected: Set[Int] = Set.empty,
      cursor: Int = 0,
      active: Boolean = false
  ): MultiChoice = MultiChoice(label, options, selected, cursor, active)

  def form[M](
      title: String,
      fields: View[M]*
  ): Form[M] = Form(title, fields)

  def spinner(
      label: String = "",
      frame: Int = 0,
      style: SpinnerStyle = SpinnerStyle.Dots
  ): Spinner = Spinner(label, frame, style)

  def columns[M](elements: View[M]*): Columns[M] = Columns(elements)

  def chart(data: (Element, Double)*): Chart = Chart(data)

  /** Create a decorative banner.
    *
    * @param content
    *   the content element to display in the banner
    * @return
    *   a Banner with default double-line borders (use .border() to change)
    */
  def banner[M](content: View[M]): Banner[M] = Banner(content, Border.Double)

  /** Create an empty banner.
    *
    * @return
    *   an empty Banner with default double-line borders (use .border() to change)
    */
  def banner(): Banner[Nothing] = Banner(Text(""), Border.Double)

  /* ---- Text Formatting ---- */

  def underline[M](
      char: Element = Text("─"),
      color: Color = Color.NoColor
  )(element: View[M]): Underline[M] =
    Underline(element, char.render, if (color == Color.NoColor) None else Some(color))

  @deprecated("Use underline(char, color) instead", "0.6.0")
  def underlineColored[M](char: Element, color: Color)(element: View[M]): Underline[M] =
    underline(char, color)(element)

  def style[M](s: Style)(element: View[M]): Styled[M] = Styled(s, element)

  def ol[M](items: View[M]*): OrderedList[M] = OrderedList(items)

  def ul[M](items: View[M]*): UnorderedList[M] = UnorderedList(items)

  def ul[M](bullet: String)(items: View[M]*): UnorderedList[M] =
    UnorderedList(items, bullet)

  /* ---- Alignment ---- */

  def center[M](element: View[M], width: Int): Centered[M] = Centered(element, width)

  /* Centred in the width its parent lays it out in */
  def center[M](element: View[M]): AutoCentered[M] = AutoCentered(element)

  def leftAlign[M](element: View[M], width: Int): LeftAligned[M] =
    LeftAligned(element, width)

  def rightAlign[M](element: View[M], width: Int): RightAligned[M] =
    RightAligned(element, width)

  def wrap[M](element: View[M], width: Int): Wrapped[M] = Wrapped(element, width)

  /* Spaces spread so every line but the last fills `width` */
  def justify[M](element: View[M], width: Int): Justified[M] =
    Justified(element, width)

  /* As justify, the last line too */
  def justifyAll[M](element: View[M], width: Int): Justified[M] =
    Justified(
      element,
      width,
      justifyLastLine = true
    )

  /* ---- Margins ---- */

  def margin[M](prefix: Element)(elements: View[M]*): Margin[M] =
    Margin(prefix.render, elements, None)

  def marginColor[M](prefix: Element, color: Color)(elements: View[M]*): Margin[M] =
    Margin(prefix.render, elements, Some(color))

  /* ---- Implicits ---- */

  /** Automatic conversion from String to Text element. Allows using strings directly wherever
    * Elements are expected.
    *
    * @param s
    *   the string to convert
    * @return
    *   a Text element containing the string
    */
  implicit def stringToText(s: String): Text = Text(s)

  /** Automatic conversion from Seq[String] to Seq[Element]. Allows using string sequences directly
    * with varargs expansion.
    *
    * @param strings
    *   the sequence of strings to convert
    * @return
    *   a sequence of Text elements
    */
  implicit def stringSeqToElementSeq(strings: Seq[String]): Seq[Element] =
    strings.map(Text(_))

  /* Scala 2 won't convert inside nested Seqs once `table` is generic in its message type */
  implicit def stringRowsToElementRows(rows: Seq[Seq[String]]): Seq[Seq[Element]] =
    rows.map(_.map(Text(_)))

}
