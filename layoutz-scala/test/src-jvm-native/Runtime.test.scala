package layoutz

class RuntimeSpecs extends munit.FunSuite {

  test("Key ADT construction and pattern matching") {
    val charKey = Key.Char('a')
    val ctrlKey = Key.Ctrl('A')
    val unknownKey = Key.Unknown(128)
    val enterKey = Key.Enter
    val escapeKey = Key.Escape

    charKey match {
      case Key.Char(c) => assert(c == 'a')
    }

    ctrlKey match {
      case Key.Ctrl(c) => assert(c == 'A')
    }

    unknownKey match {
      case Key.Unknown(code) => assert(code == 128)
    }

    assert(enterKey == Key.Enter)
    assert(escapeKey == Key.Escape)
  }

  test("Key parsing logic (through public interface)") {
    val charA = Key.Char('a')
    val charPlus = Key.Char('+')
    val charMinus = Key.Char('-')

    assert(charA.c == 'a')
    assert(charPlus.c == '+')
    assert(charMinus.c == '-')
  }

  test("LayoutzApp trait basic functionality") {
    object TestCounterApp extends LayoutzApp[Int, String] {
      def init: (Int, Cmd[String]) = (0, Cmd.none)
      def update(msg: String, state: Int): (Int, Cmd[String]) = msg match {
        case "inc" => (state + 1, Cmd.none)
        case "dec" => (state - 1, Cmd.none)
        case _     => (state, Cmd.none)
      }
      def subscriptions(state: Int): Sub[String] = Sub.onKeyPress {
        case Key.Char('+') => Some("inc")
        case Key.Char('-') => Some("dec")
        case _             => None
      }
      def view(state: Int): Element = layout(
        s"Count: $state",
        "Press +/- to change"
      )
    }

    assert(TestCounterApp.init == (0, Cmd.none))
    assert(TestCounterApp.update("inc", 5) == (6, Cmd.none))
    assert(TestCounterApp.update("dec", 5) == (4, Cmd.none))
    assert(TestCounterApp.update("unknown", 5) == (5, Cmd.none))

    val view = TestCounterApp.view(42)
    assert(view.render.contains("Count: 42"))
    assert(view.render.contains("Press +/- to change"))
  }

  test("LayoutzApp polymorphism") {
    object SimpleApp extends LayoutzApp[String, Char] {
      def init: (String, Cmd[Char]) = ("hello", Cmd.none)
      def update(msg: Char, state: String): (String, Cmd[Char]) =
        (state + msg, Cmd.none)
      def subscriptions(state: String): Sub[Char] = Sub.onKeyPress {
        case Key.Char(c) if c.isLetter => Some(c)
        case _                         => None
      }
      def view(state: String): Element = s"Text: $state"
    }

    val app: LayoutzApp[String, Char] = SimpleApp
    assert(app.init == ("hello", Cmd.none))
    assert(app.update('!', "test") == ("test!", Cmd.none))

    val sub = app.subscriptions("test")
    assert(sub != null)

    val view = app.view("world")
    assert(view.render == "Text: world")
  }

  /** Mock terminal for testing */
  class MockTerminal extends Terminal {
    val outputs = collection.mutable.ArrayBuffer[String]()
    var inputQueue = collection.mutable.ArrayBuffer[Int]()
    var rawMode = false
    var cursorHidden = false

    def enterRawMode(): Unit = rawMode = true
    def exitRawMode(): Unit = rawMode = false
    def clearScreen(): Unit = outputs += "[CLEAR]"
    def clearScrollback(): Unit = outputs += "[CLEAR_SCROLLBACK]"
    def hideCursor(): Unit = cursorHidden = true
    def showCursor(): Unit = cursorHidden = false
    def write(text: String): Unit = outputs += text
    def writeLine(text: String): Unit = outputs += text + "\n"
    def flush(): Unit = outputs += "[FLUSH]"

    def readInput(): Int =
      if (inputQueue.nonEmpty) inputQueue.remove(0)
      else throw new RuntimeException("No input available")

    def readInputNonBlocking(): Option[Int] =
      if (inputQueue.nonEmpty) Some(inputQueue.remove(0))
      else None

    def close(): Unit = outputs += "[CLOSED]"
    def terminalWidth(): Int = 80

    def queueInput(chars: String): Unit =
      inputQueue ++= chars.map(_.toInt)

    def queueInput(code: Int): Unit =
      inputQueue += code

    def getOutput: String = outputs.mkString("")
    def clearOutput(): Unit = outputs.clear()
  }

  /* Holds input back until the runtime has drawn a frame with handlers: until the mouse is on */
  class GatedTerminal(size: (Int, Int) = (0, 80)) extends MockTerminal {
    @volatile private var mouseOn = false
    override def terminalSize(): (Int, Int) = size
    override def write(text: String): Unit = {
      if (text.contains("\u001b[?1000h")) mouseOn = true
      synchronized(super.write(text))
    }
    override def readInput(): Int = {
      val deadline = System.currentTimeMillis() + 3000
      while (!mouseOn && System.currentTimeMillis() < deadline) Thread.sleep(5)
      synchronized(if (inputQueue.nonEmpty) inputQueue.remove(0) else -1)
    }
    override def readInputNonBlocking(): Option[Int] = synchronized(super.readInputNonBlocking())
  }

  test("run method accepts named parameters") {
    object TestApp extends LayoutzApp[Unit, Unit] {
      def init = ((), Cmd.none)
      def update(msg: Unit, state: Unit) = ((), Cmd.none)
      def subscriptions(state: Unit) = Sub.none
      def view(state: Unit) = Text("test")
    }

    val (state, _) = TestApp.init
    assert(TestApp.view(state).render == "test")
  }

  test("key parsing") {
    val parser = KeyParser
    val mockTerminal = new MockTerminal()

    assert(KeyParser.parse(65, mockTerminal) == Key.Char('A'))
    assert(KeyParser.parse(97, mockTerminal) == Key.Char('a'))
    assert(KeyParser.parse(43, mockTerminal) == Key.Char('+'))
    assert(KeyParser.parse(45, mockTerminal) == Key.Char('-'))

    assert(KeyParser.parse(10, mockTerminal) == Key.Enter)
    assert(KeyParser.parse(13, mockTerminal) == Key.Enter)
    assert(KeyParser.parse(9, mockTerminal) == Key.Tab)
    assert(KeyParser.parse(127, mockTerminal) == Key.Backspace)

    assert(KeyParser.parse(1, mockTerminal) == Key.Ctrl('A'))

    mockTerminal.queueInput("[A") // Up
    assert(KeyParser.parse(27, mockTerminal) == Key.Up)

    mockTerminal.queueInput("[B") // Down
    assert(KeyParser.parse(27, mockTerminal) == Key.Down)

    mockTerminal.queueInput("[C") // Right
    assert(KeyParser.parse(27, mockTerminal) == Key.Right)

    mockTerminal.queueInput("[D") // Left
    assert(KeyParser.parse(27, mockTerminal) == Key.Left)
  }

  test("counter app keys work") {
    val parser = KeyParser
    val mockTerminal = new MockTerminal()

    assert(KeyParser.parse(43, mockTerminal) == Key.Char('+'))
    assert(KeyParser.parse(45, mockTerminal) == Key.Char('-'))

    val plusResult = KeyParser.parse(43, mockTerminal)
    val minusResult = KeyParser.parse(45, mockTerminal)

    assert(plusResult == Key.Char('+'))
    assert(minusResult == Key.Char('-'))
  }

  test("counter app simulation") {
    case class CounterState(count: Int)
    sealed trait CounterMsg
    case object Inc extends CounterMsg
    case object Dec extends CounterMsg

    def onKey(k: Key): Option[CounterMsg] = k match {
      case Key.Char('+') => Some(Inc)
      case Key.Char('-') => Some(Dec)
      case _             => None
    }

    val parser = KeyParser
    val mockTerminal = new MockTerminal()

    val plusKey = KeyParser.parse(43, mockTerminal)
    val plusMsg = onKey(plusKey)
    assert(plusMsg == Some(Inc))

    val minusKey = KeyParser.parse(45, mockTerminal)
    val minusMsg = onKey(minusKey)
    assert(minusMsg == Some(Dec))
  }

  test("mock terminal functionality") {
    val terminal = new MockTerminal()

    terminal.clearScreen()
    terminal.write("hello")
    terminal.writeLine("world")
    terminal.flush()

    val output = terminal.getOutput
    assert(output.contains("[CLEAR]"))
    assert(output.contains("hello"))
    assert(output.contains("world"))
    assert(output.contains("[FLUSH]"))

    terminal.queueInput("abc")
    assert(terminal.readInput() == 'a'.toInt)
    assert(terminal.readInputNonBlocking() == Some('b'.toInt))
    assert(terminal.readInput() == 'c'.toInt)
    assert(terminal.readInputNonBlocking() == None)
  }

  test("layoutz app basic functionality") {
    case class TestState(value: Int = 0, message: String = "initial")
    sealed trait TestMessage
    case object Increment extends TestMessage
    case object Decrement extends TestMessage
    case class SetMessage(msg: String) extends TestMessage

    class TestApp extends LayoutzApp[TestState, TestMessage] {
      def init: (TestState, Cmd[TestMessage]) = (TestState(), Cmd.none)

      def update(
          msg: TestMessage,
          state: TestState
      ): (TestState, Cmd[TestMessage]) = msg match {
        case Increment     => (state.copy(value = state.value + 1), Cmd.none)
        case Decrement     => (state.copy(value = state.value - 1), Cmd.none)
        case SetMessage(m) => (state.copy(message = m), Cmd.none)
      }

      def subscriptions(state: TestState): Sub[TestMessage] = Sub.onKeyPress {
        case Key.Char('+') => Some(Increment)
        case Key.Char('-') => Some(Decrement)
        case Key.Char('h') => Some(SetMessage("hello"))
        case _             => None
      }

      def view(state: TestState): Element = layout(
        s"Value: ${state.value}",
        s"Message: ${state.message}"
      )
    }

    val app = new TestApp()

    val (initialState, initialCmd) = app.init
    assert(initialState.value == 0)
    assert(initialState.message == "initial")
    assert(initialCmd == Cmd.none)

    val (incrementedState, _) = app.update(Increment, initialState)
    assert(incrementedState.value == 1)

    val (decrementedState, _) = app.update(Decrement, incrementedState)
    assert(decrementedState.value == 0)

    val sub = app.subscriptions(initialState)
    assert(sub != null)

    val view = app.view(initialState)
    val rendered = view.render
    assert(rendered.contains("Value: 0"))
    assert(rendered.contains("Message: initial"))
  }

  test("stty terminal creation") {
    SttyTerminal.create() match {
      case Right(_)    =>
      case Left(error) => assert(error.isInstanceOf[TerminalError])
    }
  }

  test("runtime integration") {
    case class CounterState(count: Int = 0)
    sealed trait CounterMsg
    case object Increment extends CounterMsg
    case object Decrement extends CounterMsg

    object TestCounter extends LayoutzApp[CounterState, CounterMsg] {
      def init: (CounterState, Cmd[CounterMsg]) = (CounterState(), Cmd.none)
      def update(
          msg: CounterMsg,
          state: CounterState
      ): (CounterState, Cmd[CounterMsg]) =
        msg match {
          case Increment => (state.copy(count = state.count + 1), Cmd.none)
          case Decrement => (state.copy(count = state.count - 1), Cmd.none)
        }
      def subscriptions(state: CounterState): Sub[CounterMsg] = Sub.onKeyPress {
        case Key.Char('+') => Some(Increment)
        case Key.Char('-') => Some(Decrement)
        case _             => None
      }
      def view(state: CounterState): Element = layout(s"Count: ${state.count}")
    }

    val mockTerminal = new MockTerminal()
    mockTerminal.queueInput("++-")
    mockTerminal.queueInput(17)

    val parser = KeyParser
    assert(KeyParser.parse(43, mockTerminal) == Key.Char('+'))
    assert(KeyParser.parse(45, mockTerminal) == Key.Char('-'))

    val app = TestCounter
    val sub = app.subscriptions(CounterState())
    assert(sub != null)

    val (initialState, _) = app.init
    val (afterIncrement, _) = app.update(Increment, initialState)
    assert(afterIncrement.count == 1)

    val config = RuntimeConfig(
      tickIntervalMs = 50,
      renderIntervalMs = 10,
      quitKey = Key.Ctrl('Q'),
      showQuitMessage = false,
      quitMessage = "",
      clearOnStart = false,
      clearOnExit = false,
      alignment = Alignment.Left
    )

    val runtimeResult = LayoutzRuntime.run(app, config, Some(mockTerminal))
    runtimeResult match {
      case Right(_)    => assert(true)
      case Left(error) => assert(error.isInstanceOf[RuntimeError])
    }
  }

  test("SGR mouse reports") {
    val t = new MockTerminal()
    t.queueInput("[<0;6;2M")
    assertEquals(KeyParser.parseInput(27, t), InputEvent.Mouse(MouseEvent(0, 1, 5, press = true)))
    t.queueInput("[<0;6;2m")
    val release = KeyParser.parseInput(27, t)
    assertEquals(release, InputEvent.Mouse(MouseEvent(0, 1, 5, press = false)))

    val left = MouseEvent(0, 0, 0, press = true)
    assert(left.isLeftPress)
    assert(!left.copy(press = false).isLeftPress)
    assert(!left.copy(button = 4).isLeftPress) // shift-click
    val wheelUp = MouseEvent(64, 0, 0, press = true)
    val wheelDown = MouseEvent(65, 0, 0, press = true)
    assert(wheelUp.isWheel && !wheelUp.isLeftPress)
    assertEquals(wheelUp.wheelDelta, -1)
    assertEquals(wheelDown.wheelDelta, 1)

    /* keys still parse, and parse() reads a mouse report as Unknown rather than Escape */
    t.queueInput("[A")
    assertEquals(KeyParser.parseInput(27, t), InputEvent.KeyIn(Key.Up))
    t.queueInput("[<0;1;1M")
    assertEquals(KeyParser.parse(27, t), Key.Unknown(27))
  }

  test("runtime sends clicks and wheel to the element under the mouse") {
    sealed trait Msg
    case object Inc extends Msg
    case object Dec extends Msg
    case class Wheel(d: Int) extends Msg
    val seen = new java.util.concurrent.ConcurrentLinkedQueue[Msg]()

    object Clicky extends LayoutzApp[Int, Msg] {
      def init = (0, Cmd.none)
      def update(msg: Msg, n: Int) = {
        seen.add(msg)
        msg match {
          case Inc      => (n + 1, Cmd.none)
          case Dec      => (n - 1, Cmd.none)
          case Wheel(d) => (n + d, Cmd.none)
        }
      }
      def subscriptions(n: Int) = Sub.none
      def view(n: Int): View[Msg] =
        layout(s"Count: $n", row(button("-", Dec), button("+", Inc))).onScroll(Wheel(_))
    }

    val t = new GatedTerminal()
    /* row 1 is " - " " + ": the + button spans columns 4-6 */
    t.queueInput("\u001b[<0;6;2M\u001b[<0;6;2m") // click +, then release
    t.queueInput("\u001b[<0;2;2M") // click -
    t.queueInput("\u001b[<0;20;1M") // click on nothing
    t.queueInput("\u001b[<65;1;1M") // wheel down over the layout
    t.queueInput("\u001b[<4;6;2M") // shift-click: ignored
    t.queueInput(17) // Ctrl-Q

    val config = RuntimeConfig(10, 10, Key.Ctrl('Q'), false, "", true, false, Alignment.Left)
    assert(LayoutzRuntime.run(Clicky, config, Some(t)).isRight)

    import scala.jdk.CollectionConverters._
    assertEquals(seen.asScala.toList, List(Inc, Dec, Wheel(1)))
    /* mouse reporting was switched on for the frame and off again on exit */
    val out = t.getOutput
    assert(out.indexOf("\u001b[?1000h") >= 0)
    assert(out.lastIndexOf("\u001b[?1000l") > out.indexOf("\u001b[?1000h"))
  }

  test("a full-screen view gets the terminal as room, and keys go to what's on screen first") {
    sealed trait Msg
    case class Moved(to: Viewport) extends Msg
    case object Typed extends Msg
    val seen = new java.util.concurrent.ConcurrentLinkedQueue[Msg]()

    object Logs extends LayoutzApp[Viewport, Msg] {
      def init = (Viewport.Top, Cmd.none)
      def update(msg: Msg, at: Viewport) = {
        seen.add(msg)
        msg match {
          case Moved(to) => (to, Cmd.none)
          case Typed     => (at, Cmd.none)
        }
      }
      /* keys a viewport doesn't take still reach the app */
      def subscriptions(at: Viewport) = Sub.onKeyPress {
        case Key.Char('x') => Some(Typed)
        case _             => None
      }
      def view(at: Viewport): View[Msg] =
        layout(
          Text("Logs"),
          viewport(at, Moved(_))((1 to 20).map(i => Text(s"line $i")): _*).fill
        )
    }

    val t = new GatedTerminal(size = (6, 20))
    /* a burst, all in before the next frame: each moves on from the last */
    t.queueInput("\u001b[B\u001b[B\u001b[<65;3;3M") // Down, Down, wheel down
    t.queueInput("\u001b[4~") // End
    t.queueInput("x")
    t.queueInput(17) // Ctrl-Q

    val config = RuntimeConfig(10, 10, Key.Ctrl('Q'), false, "", true, false, Alignment.Left)
    assert(LayoutzRuntime.run(Logs, config, Some(t)).isRight)

    import scala.jdk.CollectionConverters._
    val moves = List(Viewport(1), Viewport(2), Viewport(5), Viewport.Bottom).map(Moved(_))
    assertEquals(seen.asScala.toList, moves :+ Typed)
    /* 5 of the 20 lines fit under the title: a scrollbar, at the terminal's right edge */
    val out = t.getOutput
    assert(out.contains("line 1" + " " * 13 + "█"), out)
  }

  test("focus: the first to start with, Tab, Shift-Tab, clicks and Cmd.focus move it") {
    sealed trait Msg
    case class Up(in: String) extends Msg
    case class Focused(name: String) extends Msg
    case object Next extends Msg
    val seen = new java.util.concurrent.ConcurrentLinkedQueue[Msg]()

    object Panes extends LayoutzApp[Unit, Msg] {
      def init = ((), Cmd.none)
      def update(msg: Msg, s: Unit) = {
        seen.add(msg)
        if (msg == Next) ((), Cmd.focus("a")) else ((), Cmd.none)
      }
      def subscriptions(s: Unit) = Sub.batch(
        Sub.onFocus(Focused(_)),
        Sub.onKeyPress { case Key.Char('n') => Some(Next); case _ => None }
      )
      def view(s: Unit): View[Msg] =
        row(List("a", "b", "c").map(n =>
          box(n)("x").focusable(n).onKey { case Key.Up => Up(n) }
        ): _*)
    }

    val t = new GatedTerminal(size = (10, 40))
    t.queueInput("\u001b[A\t\u001b[A") // Up, Tab, Up
    t.queueInput("\u001b[Z\u001b[Z\u001b[A") // Shift-Tab, Shift-Tab wraps round, Up
    t.queueInput("\u001b[<0;11;2M\u001b[A") // click inside b, Up
    t.queueInput("n\u001b[A") // Cmd.focus("a"), Up
    t.queueInput(17) // Ctrl-Q

    val config = RuntimeConfig(10, 10, Key.Ctrl('Q'), false, "", true, false, Alignment.Left)
    assert(LayoutzRuntime.run(Panes, config, Some(t)).isRight)

    import scala.jdk.CollectionConverters._
    assertEquals(
      seen.asScala.toList,
      List(
        Focused("a"),
        Up("a"),
        Focused("b"),
        Up("b"),
        Focused("a"),
        Focused("c"),
        Up("c"),
        Focused("b"),
        Up("b"),
        Next,
        Focused("a"),
        Up("a")
      )
    )
  }

  test("everyFrame: frames on the beat while subscribed, none after") {
    case class Frame(t: Double)
    val times = new java.util.concurrent.ConcurrentLinkedQueue[Double]()

    object Anim extends LayoutzApp[Int, Frame] {
      def init = (0, Cmd.none)
      def update(msg: Frame, n: Int) = { times.add(msg.t); n + 1 }
      def subscriptions(n: Int) = if (n < 5) Sub.time.everyFrame(Frame(_)) else Sub.none
      def view(n: Int) = Text(s"frame $n")
    }

    /* quits once the frames are in, and a while longer to catch any extra */
    val t = new MockTerminal {
      override def readInput(): Int = {
        val deadline = System.currentTimeMillis() + 3000
        while (times.size < 5 && System.currentTimeMillis() < deadline) Thread.sleep(5)
        Thread.sleep(100)
        17
      }
    }
    val config = RuntimeConfig(10, 10, Key.Ctrl('Q'), false, "", true, false, Alignment.Left)
    assert(LayoutzRuntime.run(Anim, config, Some(t)).isRight)

    import scala.jdk.CollectionConverters._
    val ts = times.asScala.toList
    assertEquals(ts.length, 5)
    val steps = ts.zip(ts.tail).map { case (a, b) => b - a }
    assert(steps.forall(_ >= 0.0099), steps)
    assert(steps.exists(s => math.abs(s - 0.010) < 1e-6), steps)
  }

  test("key parsing: Shift-Tab") {
    val t = new MockTerminal()
    t.queueInput("[Z")
    assertEquals(KeyParser.parse(27, t), Key.ShiftTab)
  }

  test("Cmd.afterMs") {
    case class Tick(n: Int)
    val cmd = Cmd.afterMs(1000L, Tick(1))
    assert(cmd != Cmd.none)
  }

  test("Cmd.showCursor and Cmd.hideCursor") {
    val show = Cmd.showCursor
    val hide = Cmd.hideCursor
    assert(show != Cmd.none)
    assert(hide != Cmd.none)
    assert(show != hide)
  }

  test("Cmd.setTitle") {
    val cmd = Cmd.setTitle("My App")
    assert(cmd != Cmd.none)
  }

  test("Cmd variants in batch") {
    val batched = Cmd.batch(
      Cmd.setTitle("Test"),
      Cmd.hideCursor
    )
    assert(batched != Cmd.none)
  }

  test("Cmd.clipboard.read construction") {
    case class ClipResult(r: Either[String, String])
    val cmd = Cmd.clipboard.read[ClipResult](ClipResult)
    assert(cmd != Cmd.none)
  }

  test("Cmd.clipboard.write construction") {
    case class WriteResult(r: Either[String, Unit])
    val cmd = Cmd.clipboard.write[WriteResult]("hello", WriteResult)
    assert(cmd != Cmd.none)
  }

  test("Cmd.clipboard in batch") {
    case class Msg(s: String)
    val readCmd = Cmd.clipboard.read[Msg](r => Msg(r.toString))
    val writeCmd = Cmd.clipboard.write[Msg]("test", r => Msg(r.toString))
    val batched = Cmd.batch(readCmd, writeCmd)
    assert(batched != Cmd.none)
  }

  test("Ask.renderInputFrame shows value with cursor when non-empty") {
    val frame = Ask.renderInputFrame("› ", "hello", "type something")
    assert(frame.startsWith("› hello"))
    assert(frame.contains("▌"))
    assert(!frame.contains("type something"))
  }

  test("Ask.renderInputFrame shows dim placeholder when value is empty") {
    val frame = Ask.renderInputFrame("› ", "", "type something")
    assert(frame.contains("type something"))
    assert(frame.contains("[2m"))
  }

  test("Ask.renderConfirmFrame highlights the active button with a bg color") {
    val yes = Ask.renderConfirmFrame("ok?", yes = true, "Yes", "No")
    assert(yes.contains("ok?"))
    assert(yes.contains("Yes"))
    assert(yes.contains("No"))
    assert(yes.contains("[42m"))

    val no = Ask.renderConfirmFrame("ok?", yes = false, "Yes", "No")
    assert(no.contains("[41m"))
    assert(yes != no)
  }

  test("Ask.renderWriteFrame shows placeholder when empty and value otherwise") {
    val empty = Ask.renderWriteFrame("Tell me", "", "type something", "ctrl+d to submit")
    assert(empty.contains("Tell me"))
    assert(empty.contains("type something"))
    assert(empty.contains("ctrl+d to submit"))
    assert(empty.contains("[2m"))

    val typed = Ask.renderWriteFrame("Tell me", "hello\nworld", "type something", "")
    assert(typed.contains("hello"))
    assert(typed.contains("world"))
    assert(!typed.contains("type something"))
  }

  test("Ask.fuzzyScore matches subsequence and skips non-matches") {
    assert(Ask.fuzzyScore("", "anything").isDefined)
    assert(Ask.fuzzyScore("ban", "Banana").isDefined)
    assert(Ask.fuzzyScore("xyz", "Banana").isEmpty)

    val tight = Ask.fuzzyScore("ban", "Banana").get
    val loose = Ask.fuzzyScore("bna", "Banana").get
    assert(tight < loose)
  }

  test("Ask.fuzzyMatches keeps matchers and drops non-matchers") {
    val items = Seq("Banana", "Strawberry", "Watermelon", "Mango")
    val matches = Ask.fuzzyMatches("wat", items, (s: String) => s)
    assert(matches.head == "Watermelon")
    assert(!matches.contains("Banana"))
    assert(!matches.contains("Mango"))
  }

  test("Ask.renderFilterFrame shows matches with selection marker") {
    val items = Seq("apple", "banana", "cherry")
    val matches = Ask.fuzzyMatches("a", items, (s: String) => s)
    val frame = Ask.renderFilterFrame("› ", "a", matches, 0, 10, (s: String) => s)
    assert(frame.contains("›"))
    assert(frame.contains("apple"))
    assert(frame.contains("banana"))
  }

  test("Ask.renderFilterFrame reports no matches") {
    val frame = Ask.renderFilterFrame("› ", "zz", Seq.empty[String], 0, 10, (s: String) => s)
    assert(frame.contains("(no matches)"))
  }

  test("Ask.renderFileFrame marks dirs and highlights selection") {
    import layoutz.Ask.FileEntry
    val entries = Seq(FileEntry("..", true), FileEntry("src", true), FileEntry("README.md", false))
    val frame = Ask.renderFileFrame("/some/path", entries, 1, 12)
    assert(frame.contains("/some/path"))
    assert(frame.contains("src/"))
    assert(frame.contains("README.md"))
    assert(frame.contains("›"))
  }

  test("Ask.renderPagerFrame shows numbered lines and a status bar") {
    val lines = (1 to 5).map(i => s"line $i").toArray
    val frame = Ask.renderPagerFrame(lines, 0, 3, 80, lineNumbers = true)
    val parts = frame.split('\n')
    assert(parts.head.contains("line 1"))
    assert(parts.head.contains("1 │"))
    assert(parts(2).contains("line 3"))
    assert(parts.last.contains("of 5"))
  }

  test("Ask.renderPagerFrame truncates lines wider than width") {
    val long = "x" * 200
    val frame = Ask.renderPagerFrame(Array(long), 0, 1, 30, lineNumbers = false)
    val firstLine = frame.split('\n').head
    assert(firstLine.endsWith("…"))
    assert(firstLine.length <= 30)
  }

  test("Ask.renderChooseFrame marks the selected row") {
    val frame = Ask.renderChooseFrame("Pick", Seq("a", "b", "c"), 1, (s: String) => s)
    val lines = frame.split('\n')
    assert(lines.head == "Pick")
    assert(lines(1).contains("a") && !lines(1).contains("›"))
    assert(lines(2).contains("›") && lines(2).contains("b"))
    assert(lines(3).contains("c") && !lines(3).contains("›"))
  }

  test("Ask.renderChooseFrame works with no prompt") {
    val frame = Ask.renderChooseFrame("", Seq("only"), 0, (s: String) => s)
    assert(!frame.contains("\n"))
    assert(frame.contains("›"))
    assert(frame.contains("only"))
  }

  test("Ask.renderChooseManyFrame shows checkbox marks and a selection count") {
    val items = Seq("a", "b", "c")
    val frame = Ask.renderChooseManyFrame(
      "Pick",
      items,
      idx = 1,
      selected = Set(0, 2),
      limit = 0,
      (s: String) => s
    )
    assert(frame.contains("Pick"))
    assert(frame.contains("[x]"))
    assert(frame.contains("[ ]"))
    assert(frame.contains("(2)"))
    val lines = frame.split('\n')
    assert(lines(2).contains("›"))
  }

  test("Ask.renderChooseManyFrame shows N/limit badge when limit is set") {
    val frame = Ask.renderChooseManyFrame(
      "Pick",
      Seq("a", "b", "c"),
      idx = 0,
      selected = Set(0),
      limit = 2,
      (s: String) => s
    )
    assert(frame.contains("(1/2)"))
  }

  test("Ask.renderChooseManyFrame hides badge when nothing selected and no limit") {
    val frame = Ask.renderChooseManyFrame(
      "Pick",
      Seq("a", "b"),
      idx = 0,
      selected = Set.empty,
      limit = 0,
      (s: String) => s
    )
    assert(!frame.contains("(0)"))
    assert(!frame.contains("/"))
  }

}
