package layoutz

sealed trait Key
object Key {
  final case class Char(c: scala.Char) extends Key
  final case class Ctrl(c: scala.Char) extends Key
  final case class Unknown(code: Int) extends Key
  case object Enter extends Key
  case object Escape extends Key
  case object Tab extends Key
  case object ShiftTab extends Key
  case object Backspace extends Key
  case object Delete extends Key
  case object Up extends Key
  case object Down extends Key
  case object Left extends Key
  case object Right extends Key
  case object Home extends Key
  case object End extends Key
  case object PageUp extends Key
  case object PageDown extends Key
}
