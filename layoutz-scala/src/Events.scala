package layoutz

/* Why views give back a Drawn and not just a String ... to know what a click at some row and column
 * means, the runtime needs every view's rectangles and the messages they send
 *
 * Containers move their children's rectangles along as they place them
 */

/* 0-based, relative to the element that drew it */
final case class Rect(top: Int, left: Int, height: Int, width: Int) {
  def contains(row: Int, col: Int): Boolean =
    row >= top && row < top + height && col >= left && col < left + width
  def moved(dy: Int, dx: Int): Rect = copy(top = top + dy, left = left + dx)
}

/* scroll gets +1 per wheel notch down, -1 up. focus: the focusable this region is... */
final case class Handlers[+M](
    click: Option[M] = None,
    scroll: Option[Int => M] = None,
    key: Option[Key => Option[M]] = None,
    focus: Option[String] = None,
    scope: Option[String] = None
) {
  def map[N](f: M => N): Handlers[N] =
    copy(click.map(f), scroll.map(_.andThen(f)), key.map(k => (x: Key) => k(x).map(f)))
}

object Drawn {
  def apply[M](text: String, hits: List[(Rect, Handlers[M])] = Nil): Drawn[M] = {
    val n = Screen.lineCount(text)
    val widths = new Array[Int](n)
    val inks = new Array[Int](n)
    val uploads = Screen.walk(text, null, 0, 0, Screen.Plain, widths, inks)
    new Drawn(widths, inks, hits, uploads, new Screen.TextArt(text), text)
  }
}

/* What a view drew: how long each of its lines is, and how to paint it into a frame
 * (Screen.scala). hits are outermost first */
final class Drawn[+M] private[layoutz] (
    private[layoutz] val widths: Array[Int],
    /* where each line's last cell that isn't a plain space ends */
    private[layoutz] val inks: Array[Int],
    val hits: List[(Rect, Handlers[M])],
    /* kitty images, to send ahead of the cells that show them */
    private[layoutz] val uploads: String,
    private[layoutz] val art: Screen.Art,
    private var written: String
) {
  /* not a lazy val: those cost on every Drawn, and a race here only writes the same text twice */
  def text: String = {
    if (written == null) written = Screen.write(this)
    written
  }

  val height: Int = widths.length
  val width: Int = {
    var w = 0
    var i = 0
    while (i < widths.length) { w = math.max(w, widths(i)); i += 1 }
    w
  }

  /* Its lines but the empty ones at the end, as splitting its text on newlines gives: what
   * containers lay out. One, if that's all it has */
  private[layoutz] val lineCount: Int = {
    var n = height
    while (n > 0 && widths(n - 1) == 0) n -= 1
    if (height == 1) 1 else n
  }

  private[layoutz] def withHits[N](hits: List[(Rect, Handlers[N])]): Drawn[N] =
    new Drawn(widths, inks, hits, uploads, art, written)

  def clickAt(row: Int, col: Int): Option[M] =
    hits.reverseIterator.collectFirst {
      case (r, h) if h.click.isDefined && r.contains(row, col) => h.click.get
    }

  def scrollAt(delta: Int, row: Int, col: Int): Option[M] =
    hits.reverseIterator.collectFirst {
      case (r, h) if h.scroll.isDefined && r.contains(row, col) => h.scroll.get(delta)
    }

  def focusAt(row: Int, col: Int): Option[String] =
    hits.reverseIterator.collectFirst {
      case (r, h) if h.focus.isDefined && r.contains(row, col) => h.focus.get
    }

  def focusOrder: List[String] = hits.flatMap(_._2.focus)

  /* The focused view first, then what is outside every focusable */
  def keyPress(key: Key, focus: Option[String] = None): Option[M] = {
    def in(scope: Option[String]) =
      hits.reverseIterator
        .filter(_._2.scope == scope)
        .flatMap(_._2.key)
        .map(_(key))
        .collectFirst { case Some(m) => m }
    focus.flatMap(f => in(Some(f))).orElse(in(None))
  }
}

final case class OnEvent[+M](handlers: Handlers[M], element: View[M])
    extends Container[M]
    with Decoration {
  override def draw(room: Room): Drawn[M] = {
    val d = element.draw(room)
    val h = handlers.copy(scope = handlers.scope.orElse(Focus.nameOf(element)))
    d.withHits((Rect(0, 0, d.height, d.width), h) :: d.hits)
  }
  override private[layoutz] def withBorder(border: Border): OnEvent[M] =
    copy(element = element.withBorder(border))
}

final case class MapMsg[A, +M](f: A => M, element: View[A]) extends Container[M] with Decoration {
  override def draw(room: Room): Drawn[M] = {
    val d = element.draw(room)
    d.withHits(d.hits.map { case (r, h) => (r, h.map(f)) })
  }
  override private[layoutz] def withBorder(border: Border): MapMsg[A, M] =
    copy(element = element.withBorder(border))
}

final case class Focusable[+M](name: String, element: View[M])
    extends Container[M]
    with Decoration {
  override def draw(room: Room): Drawn[M] = {
    val d = element.draw(room.copy(focused = room.focus.contains(name)))
    val own = Handlers[M](focus = Some(name), scope = Some(name))
    val mine = d.hits.map { case (r, h) => (r, h.copy(scope = h.scope.orElse(Some(name)))) }
    d.withHits((Rect(0, 0, d.height, d.width), own) :: mine)
  }
  override private[layoutz] def withBorder(border: Border): Focusable[M] =
    copy(element = element.withBorder(border))
}

final case class WhenFocused[M](style: View[M] => View[M], element: View[M])
    extends Container[M]
    with Decoration {
  override def draw(room: Room): Drawn[M] = {
    val on = room.focused || room.focus.exists(f => Focus.nameOf(element).contains(f))
    (if (on) style(element) else element).draw(room)
  }
  override private[layoutz] def withBorder(border: Border): WhenFocused[M] =
    copy(element = element.withBorder(border))
}

private[layoutz] object Focus {

  /* The focusable a view is, under colour, style, handlers and sizing */
  def nameOf(v: View[_]): Option[String] = v match {
    case f: Focusable[_]    => Some(f.name)
    case d: Decoration      => nameOf(d.element)
    case f: Fill[_]         => nameOf(f.element)
    case f: Fixed[_]        => nameOf(f.element)
    case a: AutoCentered[_] => nameOf(a.element)
    case _                  => None
  }
}
