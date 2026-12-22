package layoutz

/* Views size themselves to their content ... The room around them only matters
 * under `.fill` or a fixed size, which is why its sizes are Options and filling is opt-in.
 */

final case class Room(
    width: Option[Int] = None,
    height: Option[Int] = None,
    fillWidth: Boolean = false,
    fillHeight: Boolean = false,
    focus: Option[String] = None,
    focused: Boolean = false
) {

  def widthToFill: Option[Int] = width.filter(_ => fillWidth)
  def heightToFill: Option[Int] = height.filter(_ => fillHeight)

  /* `focus` names the focusable that has it; `focused` is whether this is drawn inside it */
  def within(width: Option[Int], height: Option[Int]): Room =
    copy(width = width, height = height, fillWidth = false, fillHeight = false)

  def unsized: Room = within(None, None)

  def shrink(dw: Int, dh: Int): Room =
    copy(
      width = width.map(w => math.max(0, w - dw)),
      height = height.map(h => math.max(0, h - dh))
    )
}

object Room {
  val Natural: Room = Room()
  def apply(width: Int, height: Int): Room = Room(Some(width), Some(height))
}

/* Changes how a view looks or what it sends, never its size: sizing looks through it */
private[layoutz] trait Decoration {
  def element: View[_]
}

final case class Fill[+M](element: View[M], across: Boolean, down: Boolean) extends Container[M] {
  override def draw(room: Room): Drawn[M] = {
    val r = room.copy(fillWidth = room.fillWidth || across, fillHeight = room.fillHeight || down)
    /* the whole room and no more: what doesn't fit is cut, not pushed onto its neighbours */
    Sizing.crop(r.widthToFill, r.heightToFill, Sizing.claim(r, element.draw(r)))
  }
  override private[layoutz] def withBorder(border: Border): Fill[M] =
    copy(element = element.withBorder(border))
}

final case class Fixed[+M](element: View[M], columns: Option[Int], rows: Option[Int])
    extends Container[M] {
  override def draw(room: Room): Drawn[M] = {
    val r = room.copy(
      width = columns.orElse(room.width),
      height = rows.orElse(room.height),
      fillWidth = room.fillWidth || columns.isDefined,
      fillHeight = room.fillHeight || rows.isDefined
    )
    Sizing.crop(columns, rows, Sizing.claim(r, element.draw(r)))
  }
  override private[layoutz] def withBorder(border: Border): Fixed[M] =
    copy(element = element.withBorder(border))
}

final case class Sized[+M](build: (Int, Int) => View[M]) extends Container[M] {
  override def draw(room: Room): Drawn[M] =
    build(room.width.getOrElse(Sized.DefaultWidth), room.height.getOrElse(Sized.DefaultHeight))
      .draw(room)
}

object Sized {
  private val DefaultWidth = 80
  private val DefaultHeight = 24
}

sealed abstract private[layoutz] class Axis {
  def sizeOf(d: Drawn[_]): Int
  def isFilledBy(f: Fill[_]): Boolean
  def fixedBy(f: Fixed[_]): Option[Int]
}

private[layoutz] object Axis {
  case object Across extends Axis {
    def sizeOf(d: Drawn[_]): Int = d.width
    def isFilledBy(f: Fill[_]): Boolean = f.across
    def fixedBy(f: Fixed[_]): Option[Int] = f.columns
  }

  case object Down extends Axis {
    def sizeOf(d: Drawn[_]): Int = d.height
    def isFilledBy(f: Fill[_]): Boolean = f.down
    def fixedBy(f: Fixed[_]): Option[Int] = f.rows
  }
}

private[layoutz] object Sizing {

  /* Pad out to the whole room along the axes being filled */
  def claim[M](room: Room, d: Drawn[M]): Drawn[M] = {
    val w = room.widthToFill
    val h = room.heightToFill
    if (w.isEmpty && h.isEmpty) d
    else {
      val more = h.fold(0)(_ - d.height)
      if (more <= 0 && w.isEmpty) d
      else {
        val width = w.getOrElse(0)
        new Screen.Sketch(d.height + math.max(0, more))
          .place(d, 0, 0, padTo = width, padRows = d.height)
          .blank(0, d.height, width, more)
          .done(d.hits)
      }
    }
  }

  def crop[M](width: Option[Int], height: Option[Int], d: Drawn[M]): Drawn[M] =
    if (width.forall(_ >= d.width) && height.forall(_ >= d.height)) d
    else {
      val kept = height.fold(d.height)(math.min(_, d.height))
      val hits = d.hits.flatMap { case (r, hh) =>
        val bottom = height.fold(r.top + r.height)(math.min(_, r.top + r.height))
        val right = width.fold(r.left + r.width)(math.min(_, r.left + r.width))
        if (bottom > r.top && right > r.left)
          Some((r.copy(height = bottom - r.top, width = right - r.left), hh))
        else None
      }
      new Screen.Sketch(kept)
        .place(d, 0, 0, count = kept, clip = width.getOrElse(Int.MaxValue))
        .done(hits)
    }

  /* Escapes past the cut are kept, so colours still end and images still upload; a wide
   * character cut in half becomes a space */
  def cutLine(line: String, width: Int): String =
    if (realLength(line) <= width) line
    else {
      val out = new java.lang.StringBuilder
      var col = 0
      var cut = false
      var i = 0
      while (i < line.length)
        if (line.charAt(i) == '\u001b' && i + 1 < line.length) {
          val end = Ansi.escapeEnd(line, i)
          out.append(line, i, end)
          i = end
        } else {
          val cp = line.codePointAt(i)
          val n = Character.charCount(cp)
          val w = codePointWidth(cp)
          if (!cut && col + w <= width) {
            out.append(line, i, i + n)
            col += w
          } else if (!cut) {
            out.append(" " * (width - col))
            cut = true
          }
          i += n
        }
      out.toString
    }

  /* `.fixedWidth(20).fill` and `.fill.fixedWidth(20)` are both 20 wide, and fill down */
  private def fills(axis: Axis)(v: View[_]): Boolean = v match {
    case f: Fill[_] if axis.isFilledBy(f) => !isFixed(axis)(f.element)
    case f: Fill[_]                       => fills(axis)(f.element)
    case f: Fixed[_]                      => axis.fixedBy(f).isEmpty && fills(axis)(f.element)
    case s: Section[_]                    => fills(axis)(s.content)
    case p: Padded[_]                     => fills(axis)(p.element)
    case o: Overlay[_]                    => fills(axis)(o.base)
    case d: Decoration                    => fills(axis)(d.element)
    case _                                => false
  }

  private def isFixed(axis: Axis)(v: View[_]): Boolean = v match {
    case f: Fixed[_]   => axis.fixedBy(f).isDefined || isFixed(axis)(f.element)
    case f: Fill[_]    => isFixed(axis)(f.element)
    case o: Overlay[_] => isFixed(axis)(o.base)
    case d: Decoration => isFixed(axis)(d.element)
    case _             => false
  }

  /* Children that don't fill are drawn first; what they and the gaps leave is split evenly among
   * the ones that fill, the remainder going one each to the first */
  def share[M](children: Seq[View[M]], axis: Axis, room: Option[Int], gaps: Int)(
      roomFor: Option[Int] => Room
  ): IndexedSeq[Drawn[M]] = {
    val cs = children.toIndexedSeq
    val out = new Array[Drawn[M]](cs.length)
    val own = roomFor(None)
    var used = gaps
    var n = 0
    var i = 0
    while (i < cs.length) {
      if (fills(axis)(cs(i))) n += 1
      else { out(i) = cs(i).draw(own); used += axis.sizeOf(out(i)) }
      i += 1
    }
    if (n > 0) {
      val free = room.map(r => math.max(0, r - used))
      var k = 0
      i = 0
      while (i < cs.length) {
        if (out(i) == null) {
          out(i) = cs(i).draw(roomFor(free.map(f => f / n + (if (k < f % n) 1 else 0))))
          k += 1
        }
        i += 1
      }
    }
    scala.collection.immutable.ArraySeq.unsafeWrapArray(out)
  }
}
