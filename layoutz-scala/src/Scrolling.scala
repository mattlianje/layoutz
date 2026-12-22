package layoutz

final case class Viewport(top: Int)

object Viewport {
  val Top: Viewport = Viewport(0)
  /* the end, wherever that is: follows the content as it grows */
  val Bottom: Viewport = Viewport(Int.MaxValue)
}

final case class Scrolled[+M](at: Viewport, moved: Viewport => M, element: View[M])
    extends Container[M] {

  override def draw(room: Room): Drawn[M] = {
    val (inner, h, w) = Scrolling.inside(room, element)
    val maxTop = math.max(0, inner.height - h)
    val top = math.max(0, math.min(maxTop, at.top))

    /* to row n; past the last top row it sticks to the end */
    def to(n: Int): M = moved(if (n >= maxTop) Viewport.Bottom else Viewport(math.max(0, n)))
    val keys: Key => Option[M] = {
      case Key.Up       => Some(to(top - 1))
      case Key.Down     => Some(to(top + 1))
      case Key.PageUp   => Some(to(top - h))
      case Key.PageDown => Some(to(top + h))
      case Key.Home     => Some(to(0))
      case Key.End      => Some(to(maxTop))
      case _            => None
    }
    val shown = Scrolling.window(inner, top, h, w)
    val own =
      Handlers(scroll = Some((d: Int) => to(top + Scrolling.RowsPerNotch * d)), key = Some(keys))
    shown.withHits((Rect(0, 0, h, shown.width), own) :: shown.hits)
  }
}

/* Its own type parameter lets the content send other messages than `moved`, which a second
 * parameter list can't on Scala 2.13 */
final class ViewportOf[A](at: Viewport, moved: Viewport => A) {
  def apply[M >: A](elements: View[M]*): Scrolled[M] =
    Scrolled(at, moved, if (elements.length == 1) elements.head else Layout(elements))
}

final case class SelectList[+A](items: Seq[A], index: Int = 0) {
  def selected: Option[A] = items.lift(index)
  def moveTo(i: Int): SelectList[A] = copy(index = math.max(0, math.min(items.length - 1, i)))
}

/* Keeps row `row` in sight, as near the middle as the ends allow */
final case class Following[+M](row: Int, element: View[M]) extends Container[M] {
  override def draw(room: Room): Drawn[M] = {
    val (inner, h, w) = Scrolling.inside(room, element)
    val top = math.max(0, math.min(inner.height - h, row - h / 2))
    Scrolling.window(inner, top, h, w)
  }
}

final class SelectListOf[A, B](list: SelectList[A], moved: SelectList[A] => B, picked: A => B) {
  def apply[M >: B](draw: A => View[M]): View[M] = {
    val at = list.index
    def to(i: Int): M = moved(list.moveTo(i))
    val items = list.items.zipWithIndex.map { case (x, i) =>
      if (i == at) row("›", draw(x)).color(Color.Cyan).onClick(to(i))
      else row(" ", draw(x)).onClick(to(i))
    }
    Following(at, Layout(items))
      .onKey {
        case Key.Up                              => to(at - 1)
        case Key.Down                            => to(at + 1)
        case Key.PageUp                          => to(at - Scrolling.RowsPerPage)
        case Key.PageDown                        => to(at + Scrolling.RowsPerPage)
        case Key.Home                            => to(0)
        case Key.End                             => to(list.items.length - 1)
        case Key.Enter if list.selected.nonEmpty => picked(list.selected.get)
      }
      .onScroll(d => to(at + d))
  }
}

private[layoutz] object Scrolling {
  val RowsPerNotch = 3
  val RowsPerPage = 10

  /* The content drawn in the room it fills less the scrollbar, lines wider than that cut; the
   * height to show it in; the width the scrollbar goes after */
  def inside[M](room: Room, element: View[M]): (Drawn[M], Int, Int) = {
    val innerW = room.widthToFill.map(w => math.max(0, w - 1))
    val inner = Sizing.crop(innerW, None, element.draw(room.within(innerW, None)))
    (inner, room.heightToFill.getOrElse(inner.height), math.max(inner.width, innerW.getOrElse(0)))
  }

  /* Rows `top` until `top + h`, with a scrollbar if that isn't all of them */
  def window[M](inner: Drawn[M], top: Int, h: Int, w: Int): Drawn[M] = {
    val total = inner.height
    if (total <= h) inner
    else {
      val thumb = math.max(1, h * h / total)
      val thumbAt = top * (h - thumb) / math.max(1, total - h)
      val shown = math.max(0, math.min(h, total - top))
      val thumbEnd = math.min(shown, thumbAt + thumb)
      /* the rows shown, then the scrollbar down their right: track, thumb, track */
      val s = new Screen.Sketch(shown)
        .place(inner, 0, 0, from = top, count = shown, padTo = w, padRows = shown)
        .text("│", w, 0, down = math.min(thumbAt, shown))
        .text("█", w, thumbAt, down = thumbEnd - thumbAt)
        .text("│", w, thumbEnd, down = shown - thumbEnd)
      val hits = inner.hits.flatMap { case (r, hh) =>
        val t = math.max(0, r.top - top)
        val b = math.min(h, r.top + r.height - top)
        if (b > t) Some((r.copy(top = t, height = b - t), hh)) else None
      }
      s.done(hits)
    }
  }
}
