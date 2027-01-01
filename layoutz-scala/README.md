<div align="right">
  <sub><em>part of <a href="https://github.com/mattlianje/cabinet6"><img src="https://raw.githubusercontent.com/mattlianje/cabinet6/master/pix/d4.png" width="20" align="top" hspace="4">c6</a></em></sub>
</div>

# <img src="https://raw.githubusercontent.com/mattlianje/layoutz/refs/heads/master/pix/layoutz.png" width="60"> layoutz

**Simple, beautiful CLI output**

A lightweight, zero-dep lib to build compositional ANSI strings, terminal plots, 
and inline or full-screen Elm-style TUIs in pure Scala (JVM, JS, Native)

<p align="center">
  <img src="https://raw.githubusercontent.com/mattlianje/layoutz/refs/heads/master/demos/showcase-raymarcher-loop.gif" width="600">
  <br>
  <sub><a href="examples/ShowcaseApp.scala">ShowcaseApp.scala</a></sub>
</p>

<p align="center">
  <img src="https://raw.githubusercontent.com/mattlianje/layoutz/refs/heads/master/layoutz-scala/pix/layoutz-demo-repl.png" width="600">
</p>

## Features
- Scala 2.13, 3+ (JVM, JS, Native)
- Extend Element and easily create new primitives
     - (No component library limitations)
- Elm-style TUIs
- Mouse, focus, scrolling, resize
- Layout primitives: tables, trees, lists
- CJK widths
- Colors, ANSI styles, rich formatting
- Terminal charts and plots
- Widgets: text input, spinners, progress bars
- Kitty graphics support
- Built-in commands (file I/O, HTTP requests, clipboard handling)

## Installation
[![Maven Central](https://img.shields.io/maven-central/v/xyz.matthieucourt/layoutz_3)](https://central.sonatype.com/artifact/xyz.matthieucourt/layoutz_3)
```scala
"xyz.matthieucourt" %% "layoutz" % "1.0.0"
```
Or try it in a REPL:
```bash
scala-cli repl --dep xyz.matthieucourt::layoutz:1.0.0
```
All you need is one import:
```scala
import layoutz._
```

## Core concepts
- Everything you draw is a `View[M]`
     - Call `.render` on a View and you get back an ANSI String
     - Elements are just Views that sends no messages (`View[Nothing]`)
- `M` is the message a view sends when it's clicked or scrolled.
- Make a custom element that composes with the built-ins by extending Element

## Of note...
- With LLM's, boilerplate code that formats & "pretty-prints" is **_cheaper than ever_**...
- Thus, **_more than ever_**, "string formatting code" is spawning, and polluting domain logic
- Ultimately, **layoutz** is just a tiny, declarative DSL to combat this
- On the side, **layoutz** also has an Elm-style runtime to bring these arbitrary "Elements" to life: much like a flipbook.
   - The runtime has some little niceties built-in like common cmd's for file I/O, HTTP-requests, and a key input handler
- But at the end of the day, you can use **layoutz** merely to structure Strings (without any of the TUI stuff)

## Build TUIs
Implement **LayoutzApp** and call `.run`:
```scala
trait LayoutzApp[State, Message] {
  def init: (State, Cmd[Message])
  def update(msg: Message, state: State): (State, Cmd[Message])
  def subscriptions(state: State): Sub[Message]
  def view(state: State): View[Message]
}
```

<p align="center">
  <img src="https://raw.githubusercontent.com/mattlianje/layoutz/refs/heads/master/demos/showcase-tour.gif" width="600">
  <br>
  <sub><a href="examples/ShowcaseApp.scala">ShowcaseApp.scala</a></sub>
</p>

<p align="center">
  <img src="https://raw.githubusercontent.com/mattlianje/layoutz/refs/heads/master/demos/tile-finder.gif" width="600">
  <br>
  <sub><a href="examples/TileApp.scala">TileApp.scala</a></sub>
</p>

## Draw plots
```scala
val sin = (0 to 50).map(i => (i.toDouble, math.sin(i * 0.15) * 5))
plot(width = 50, height = 12)(Series(sin, "sin(x)").color(Color.BrightCyan))
```
<p align="center">
  <img src="https://raw.githubusercontent.com/mattlianje/layoutz/refs/heads/master/layoutz-scala/pix/layoutz-charts.png" width="600">
</p>

## Prompt the user
For one-off prompts (pickers, fuzzy finders, pagers...) you don't need a whole app. Just call `Ask`:
```scala
val places = Seq(
  "Bag End", "Bree", "Rivendell", "Erebor",
  "Edoras", "Lake-town", "Minas Tirith", "Hobbiton"
)

val name = Ask.input("Name › ", placeholder = "anonymous")
val role = Ask.choose("Role", Seq("Burglar", "Wizard", "King under the Mountain"))
val home = Ask.filter("Home › ", places)
val bio  = Ask.write("Bio")
val ok   = Ask.confirm("Save profile?")
```
<p align="center">
  <img src="https://raw.githubusercontent.com/mattlianje/layoutz/refs/heads/master/demos/ask-profile.gif" width="600">
  <br>
  <sub><a href="examples/AskProfile.scala">AskProfile.scala</a></sub>
</p>

## Show progress bars
Wrap any Iterable for a live bar, or any Iterator for a spinner. Works in any script that writes to stdout.
```scala
for (file <- loader("Resizing", files)) resize(file)
for (line <- loader.stream("Tailing", logLines())) index(line)
val n = Ask.spin("Awaking Smaug…") { Thread.sleep(1500); 42 }
```
<p align="center">
  <img src="https://raw.githubusercontent.com/mattlianje/layoutz/refs/heads/master/layoutz-scala/pix/loader-demo.gif" width="600">
  <br>
  <sub><a href="examples/LoaderExample.scala">LoaderExample.scala</a></sub>
</p>

## Performance
layoutz is fast and nimble (2X faster than Rust's Ratatui and 21X faster than Go's BubbleTea at painting). Full methodology and benches in
[bench/](bench/README.md).

<p align="center">
  <img src="https://raw.githubusercontent.com/mattlianje/layoutz/refs/heads/master/layoutz-scala/bench/results.svg" width="700">
</p>

## Reference

- [Rendering](#rendering)
- [Borders](#borders)
- [Elements](#elements)
  - [Layout](#layout)
  - [Content](#content)
  - [Form widgets](#form-widgets)
- [Custom elements](#custom-elements)
- [Views from data](#views-from-data)
- [Colors](#colors)
- [Styles](#styles)
- [Charts & plots](#charts--plots)
- [Interactive apps](#interactive-apps)
  - [Options](#options)
  - [Resizing](#resizing)
  - [Keys](#keys)
  - [Subscriptions](#subscriptions)
  - [Commands](#commands)
  - [Mouse](#mouse)
  - [Focus](#focus)
  - [Widgets](#widgets)
  - [Popups](#popups)
  - [Components](#components)
- [Prompts](#prompts)
- [Progress bars](#progress-bars)

## Rendering

```scala
elem.render     // gives a String
elem.putStrLn   // prints to console
```

You can also [write your own](#custom-elements) elements and they'll work with all the built-ins... no component library limitations.

### Chaining

Some elements are both a noun ("an underline") and a verb ("underline this"). Those can be written nested or
chained with dots. Both give you the same thing:

```scala
/* Nested style */
margin(">>")(underline()("Hello\nWorld!"))

/* Fluent style */
"Hello\nWorld!".underline.margin(">>")

// Both render:
// >> Hello
// >> World!
// >> ──────
```

These work both ways:
```
.center()
.pad()
.wrap()
.truncate()
.underline()
.margin()
.color()
.colorBg()
```

## Borders

Call `.border` on anything with a border (`box`, `statusCard`, `table`):
```scala
box("Title")("content").border(Border.Round)
table(h, r).border(Border.Thick)

/* HasBorder typeclass for generic code */
def makeThick[T: HasBorder](element: T): T = element.border(Border.Thick)
```

```scala
Border.Single                              // ┌─┐ (default)
Border.Double                              // ╔═╗
Border.Thick                               // ┏━┓
Border.Round                               // ╭─╮
Border.Ascii                               // +-+
Border.Block                               // ███
Border.Dashed                              // ┌╌┐
Border.Dotted                              // ┌┈┐
Border.InnerHalfBlock                      // ▗▄▖
Border.OuterHalfBlock                      // ▛▀▜
Border.Markdown                            // |-|
Border.Custom(corner = "+", horizontal = "=", vertical = "|")
Border.None                                // no borders
```

## Elements

### Layout

#### Stacking & rows
```scala
vstack("First", "Second", "Third")
// First
// Second
// Third

row("Left", "Middle", "Right")
// Left Middle Right

row("Left", "Middle", "Right").gap(3)
// Left   Middle   Right

columns(vstack("A", "B"), vstack("C", "D"))
// A  C
// B  D
```

#### Spacing & rules
```scala
vstack("Line 1", br, "Line 2")

hr                         // ──────────────...
hr.char("~")               // custom char
hr.width(10).char("=")     // ==========

vr(3)
space(10)
empty
```

#### Text transforms
```scala
"TITLE".center(20)     // │        TITLE       │
"Left".leftAlign(20)   // │Left                │
"Right".rightAlign(20) // │               Right│

"Spread this out".justify(30)
// │Spread         this        out│

"Long text here that should wrap".wrap(20)
// Long text here that
// should wrap

"Very long text that will be cut off".truncate(15)    // Very long te...
"Custom ellipsis example text here".truncate(20, "…") // Custom ellipsis exa…

"content".pad(2)
// │           │
// │           │
// │  content  │
// │           │
// │           │

"Title".underline()
// Title
// ─────
"Custom".underline("=")
// Custom
// ══════

vstack(
  "Ooops!",
  row("val result: Int = ", underline("^")("getString()")),
  "Expected Int, found String"
).margin("[error]")
// [error] Ooops!
// [error] val result: Int =  getString()
// [error]                    ^^^^^^^^^^^
// [error] Expected Int, found String
```
<!-- pics hidden for now: pix/example-vr.png, pix/example-compiler.png -->

### Content

#### Text, sections & key-values
```scala
"Simple text"

section("Config")(kv("env" -> "prod"))
// === Config ===
// env: prod

kv("name" -> "Alice", "role" -> "admin")
// name: Alice
// role: admin
```

#### Boxes, cards & banners
```scala
box("Summary")(kv("total" -> "42"))
// ┌──Summary──┐
// │ total: 42 │
// └───────────┘

box("Fancy")("content").border(Border.Double)
// ╔══Fancy══╗
// ║ content ║
// ╚═════════╝

box("Smooth")("content").border(Border.Round)
// ╭──Smooth──╮
// │ content  │
// ╰──────────╯

row(statusCard("CPU", "45%"), statusCard("MEM", "2.1G"))
// ┌───────┐ ┌────────┐
// │ CPU   │ │ MEM    │
// │ 45%   │ │ 2.1G   │
// └───────┘ └────────┘

banner("System Dashboard").border(Border.Double)
// ╔══════════════════╗
// ║ System Dashboard ║
// ╚══════════════════╝
```

#### Lists & trees
```scala
ul("Backend", ul("API", ul("REST", "GraphQL"), "DB"), "Frontend")
// • Backend
//   ◦ API
//     ▪ REST
//     ▪ GraphQL
//   ◦ DB
// • Frontend

ol("Setup", ol("Install deps", ol("npm", "pip"), "Configure"), "Deploy")
// 1. Setup
//   a. Install deps
//     i. npm
//     ii. pip
//   b. Configure
// 2. Deploy

tree("Project")(
  tree("src")(
    tree("main")(tree("App.scala")),
    tree("test")(tree("AppTest.scala"))
  )
)
// Project
// └── src/
//     ├── main/
//     │   └── App.scala
//     └── test/
//         └── AppTest.scala
```

#### Table
```scala
table(
  headers = Seq("Name", "Age", "City"),
  rows = Seq(
    Seq("Alice", "30", "New York"),
    Seq("Bob", "25"),
    Seq("Charlie", "35", "London")
  )
)
// ┌─────────┬─────┬──────────┐
// │ Name    │ Age │ City     │
// ├─────────┼─────┼──────────┤
// │ Alice   │ 30  │ New York │
// │ Bob     │ 25  │          │
// │ Charlie │ 35  │ London   │
// └─────────┴─────┴──────────┘
```

#### Progress & spinners
```scala
inlineBar("Download", 0.75)
// Download [███████████████─────] 75%

spinner("Loading", frame, SpinnerStyle.Dots)   // ⠋ ⠙ ⠹ ⠸ ⠼ ⠴ ⠦ ⠧ ⠇ ⠏
spinner("Loading", frame, SpinnerStyle.Line)   // | / - \
spinner("Loading", frame, SpinnerStyle.Clock)  // 🕐 🕑 🕒 🕓 🕔 🕕 🕖 🕗 🕘 🕙 🕚 🕛
spinner("Loading", frame, SpinnerStyle.Bounce) // ⠁ ⠂ ⠄ ⠂
spinner("Loading", frame, SpinnerStyle.Earth)  // 🌍 🌎 🌏
spinner("Loading", frame, SpinnerStyle.Moon)   // 🌑 🌒 🌓 🌔 🌕 🌖 🌗 🌘
spinner("Loading", frame, SpinnerStyle.Grow)   // ▏ ▎ ▍ ▌ ▋ ▊ ▉ █ ▉ ▊ ▋ ▌ ▍ ▎
spinner("Loading", frame, SpinnerStyle.Arrow)  // ← ↖ ↑ ↗ → ↘ ↓ ↙
```

#### Inline images

You can show images with the [kitty graphics protocol](https://sw.kovidgoyal.net/kitty/graphics-protocol/). They're
elements like any other, so you can drop them into boxes, tables and so on.
```scala
vstack(
  row(
    box("the gracie hunter")(kitty.image("pix/sakuraba.png", cols = 35, rows = 14)),
    box("stats")(kv("flying" -> "yes", "opponent" -> "grounded", "rules" -> "PRIDE"))
  )
).putStrLn
```
<p align="center">
  <img src="https://raw.githubusercontent.com/mattlianje/layoutz/refs/heads/master/layoutz-scala/pix/kitty-sakuraba.png" width="600">
</p>

Or build one straight from raw RGBA pixels with `kittyRGBA`:
```scala
val (w, h) = (96, 96)
val pixels = Array.tabulate(w * h * 4) { i =>
  val p = i / 4; val x = p % w; val y = p / w
  (i % 4 match {
    case 0 => x * 255 / w
    case 1 => y * 255 / h
    case 2 => 255 - (x * 255 / w)
    case _ => 255
  }).toByte
}

val pic = kittyRGBA(pixels, pxW = w, pxH = h, cols = 18, rows = 9)

box("gradient")(pic).putStrLn
```
<p align="center">
  <img src="https://raw.githubusercontent.com/mattlianje/layoutz/refs/heads/master/layoutz-scala/pix/kitty-raw.png" width="600">
</p>

You'll need a terminal that supports it (kitty, WezTerm, Ghostty).


### Form widgets

```scala
textInput("Username", "alice", "Enter name", active = true)
SingleChoice("Mood?", Seq("great", "okay", "meh"), selected = 0, active = true)
MultiChoice("Colors?", Seq("Red", "Blue"), selected = Set(0), cursor = 1, active = true)
// > Username: alice_
// > Mood?
//   ► ● great
//     ○ okay
//     ○ meh
```

## Custom elements

Extend `Element` and implement `render`:
```scala
case class Square(size: Int) extends Element {
  def render: String = {
    if (size < 2) return ""
    val width = size * 2 - 2
    val top = "┌" + ("─" * width) + "┐"
    val middle = (1 to size - 2).map(_ => "│" + (" " * width) + "│")
    val bottom = "└" + ("─" * width) + "┘"
    (top +: middle :+ bottom).mkString("\n")
  }
}

row(Square(2), Square(4), Square(6))
// ┌──┐ ┌──────┐ ┌──────────┐
// └──┘ │      │ │          │
//      │      │ │          │
//      └──────┘ │          │
//               │          │
//               └──────────┘
```
<!-- pic hidden for now: pix/example-custom.png -->

## Views from data
Elements are just values, so use normal Scala collection code to build them:
```scala
case class User(name: String, role: String)
val users = Seq(User("Alice", "Admin"), User("Bob", "User"), User("Tom", "User"))

section("Users by Role")(
  vstack(
    users.groupBy(_.role).map { case (role, roleUsers) =>
      box(role)(ul(roleUsers.map(u => Text(u.name)): _*))
    }.toSeq: _*
  )
)

// === Users by Role ===
// ┌──Admin──┐
// │ • Alice │
// └─────────┘
// ┌──User──┐
// │ • Bob  │
// │ • Tom  │
// └────────┘
```

## Colors

Set the text color with `.color` and the background with `.colorBg`:

```scala
Seq(
  Color.Red("The quick brown fox..."),
  "The quick brown fox...".color(Color.BrightCyan),
  "The quick brown fox...".underlineColored("~", Color.Red),
  "The quick brown fox...".marginColored("[INFO]", Color.Cyan)
).foreach(_.putStrLn)
```

<p align="center">
  <img src="https://raw.githubusercontent.com/mattlianje/layoutz/refs/heads/master/layoutz-scala/pix/layoutz-colours-2.png" width="600">
</p>

```scala
Color.Black
Color.Red
Color.Green
Color.Yellow
Color.Blue
Color.Magenta
Color.Cyan
Color.White
Color.BrightBlack
Color.BrightRed
Color.BrightGreen
Color.BrightYellow
Color.BrightBlue
Color.BrightMagenta
Color.BrightCyan
Color.BrightWhite
Color.Full(196)               // 256-color palette (0-255)
Color.True(255, 128, 0)       // 24-bit RGB
Color.NoColor                 // Conditional no-op
```

```scala
import layoutz._

val palette   = tightRow((16 to 231 by 7).map(i => "█".color(Color.Full(i))): _*)
val redToBlue = tightRow((0 to 255 by 8)
   .map(i => "█".color(Color.True(i, 100, 255 - i))): _*)
val greenFade = tightRow((0 to 255 by 8)
   .map(i => "█".color(Color.True(0, 255 - i, i))): _*)
val rainbow   = tightRow((0 to 255 by 8).map { i =>
  val r = if (i < 128) i * 2 else 255
  val g = if (i < 128) 255 else (255 - i) * 2
  val b = if (i > 128) (i - 128) * 2 else 0
  "█".color(Color.True(r, g, b))
}: _*)

vstack(palette, redToBlue, greenFade, rainbow)
```

<p align="center">
  <img src="https://raw.githubusercontent.com/mattlianje/layoutz/refs/heads/master/layoutz-scala/pix/layoutz-colours-1.png" width="600">
</p>

## Styles
```scala
"text".style(Style.Bold)
"text".color(Color.Red).style(Style.Bold)
"text".style(Style.Bold ++ Style.Italic ++ Style.Underline)
```

<p align="center">
  <img src="https://raw.githubusercontent.com/mattlianje/layoutz/refs/heads/master/layoutz-scala/pix/layoutz-styles-1.png" width="600">
</p>

```scala
Style.Bold
Style.Dim
Style.Italic
Style.Underline
Style.Blink
Style.Reverse
Style.Hidden
Style.Strikethrough
Style.NoStyle
Style.Bold ++ Style.Italic  // combine with ++
```

<p align="center">
  <img src="https://raw.githubusercontent.com/mattlianje/layoutz/refs/heads/master/layoutz-scala/pix/layoutz-styles-2.png" width="600">
</p>

## Charts & plots

```
plot        Series(points, label)
pie         Slice(value, label)
bar         Bar(value, label)
stackedBar  StackedBar(Seq[Bar], label)
boxPlot     BoxData(label, min, q1, median, q3, max)
heatmap     HeatmapData(rows, rowLabels, colLabels)
chart       (label, value)*
sparkline   Seq[Double]
```

<details>
<summary>Code</summary>

```scala
val sin = (0 to 60).map(i => (i.toDouble, math.sin(i * 0.15) * 5))
val cos = (0 to 60).map(i => (i.toDouble, math.cos(i * 0.15) * 5))

val charts = vstack(
  row(
    box("plot")(plot(width = 52, height = 10)(
      Series(sin, "sin(x)").color(Color.BrightCyan),
      Series(cos, "cos(x)").color(Color.BrightMagenta)
    )).border(Border.Round),
    box("pie")(pie(width = 32, height = 8)(
      Slice(50, "Liquor"), Slice(20, "Protein"), Slice(10, "Water"), Slice(20, "Fun")
    )).border(Border.Round)
  ),
  row(
    box("bar")(bar(width = 28, height = 9)(
      Bar(100, "Mon").color(Color.BrightBlue), Bar(120, "Tue").color(Color.BrightMagenta),
      Bar(110, "Wed").color(Color.BrightCyan), Bar(85, "Thu").color(Color.BrightYellow)
    )).border(Border.Round),
    box("stackedBar")(stackedBar(width = 28, height = 7)(
      StackedBar(Seq(Bar(30, "Q1"), Bar(20, "Q2"), Bar(25, "Q3")), "2023"),
      StackedBar(Seq(Bar(35, "Q1"), Bar(25, "Q2"), Bar(30, "Q3")), "2024"),
      StackedBar(Seq(Bar(40, "Q1"), Bar(30, "Q2"), Bar(35, "Q3")), "2025")
    )).border(Border.Round),
    box("boxPlot")(boxPlot(height = 9)(
      BoxData("A", min = 10, q1 = 25, median = 50, q3 = 75, max = 90).color(Color.BrightCyan),
      BoxData("B", min = 20, q1 = 40, median = 55, q3 = 70, max = 85).color(Color.BrightMagenta),
      BoxData("C", min = 5, q1 = 30, median = 45, q3 = 60, max = 95).color(Color.BrightYellow)
    )).border(Border.Round)
  ),
  row(
    box("heatmap")(Heatmap(
      HeatmapData(
        rows = Seq(
          Seq(12.0, 15.0, 22.0, 28.0, 30.0, 25.0),
          Seq(14.0, 18.0, 25.0, 32.0, 35.0, 28.0),
          Seq(10.0, 13.0, 20.0, 26.0, 28.0, 22.0),
          Seq(16.0, 20.0, 27.0, 31.0, 30.0, 33.0)
        ),
        rowLabels = Seq("Mon", "Tue", "Wed", "Thu"),
        colLabels = Seq("6am", "9am", "12pm", "3pm", "6pm", "9pm")
      ),
      cellWidth = 5
    )).border(Border.Round),
    vstack(
      box("chart")(chart(("Web", 10.0), ("Mobile", 20.0), ("API", 15.0))).border(Border.Round),
      box("sparkline")(sparkline(Seq(1, 4, 2, 8, 5, 7, 3, 6, 9, 4, 6, 8, 5, 9)).color(Color.BrightGreen)).border(Border.Round)
    )
  )
)
println(charts.render)
```

</details>

<p align="center">
  <img src="https://raw.githubusercontent.com/mattlianje/layoutz/refs/heads/master/layoutz-scala/pix/layoutz-charts-all.png" width="700">
  <br>
  <sub><a href="../demos/shots/AllCharts.scala">AllCharts.scala</a></sub>
</p>

## Interactive apps

**layoutz** via `LayoutzApp` offers a little and powerful [Elm](https://guide.elm-lang.org/architecture/) runtime
that spawns a few threads to let you bring anything to life in your terminal

> [!NOTE]
> `LayoutzApp` is JVM and Native only for now

```scala
trait LayoutzApp[State, Message] {
  def init: (State, Cmd[Message])
  def update(msg: Message, state: State): (State, Cmd[Message])
  def subscriptions(state: State): Sub[Message]
  def view(state: State): View[Message]   // a plain Element works too
}
```

When there's no command to run, `update` can return just the state:
```scala
def update(msg: Msg, state: State) = msg match {
  case Increment => state.copy(count = state.count + 1)
  case LoadData  => (state.copy(loading = true), Cmd.file.read("data.txt", DataLoaded))
}
```

[TileApp.scala](examples/TileApp.scala) shows you pretty much all you can do in terms of fanciness with a LayoutzApp
and a few hundred lines of code.

<p align="center">
  <img src="https://raw.githubusercontent.com/mattlianje/layoutz/refs/heads/master/demos/tile.gif" width="600">
</p>

### Options
These are the knobs you can turn on the runtime.

Full-screen apps use the terminal's alternate screen, so
your shell and its scrollback come back untouched when the app quits.

```scala
val last: State = app.run(
  inline          = false,              // true draws under what's already printed, no alternate screen
  quitKeys        = Seq(Key.Ctrl('Q')), // any of these ends the app
  maxFps          = 60,                 // frame cap; changes in between share one frame
  clearOnExit     = true,               // false leaves the last frame on screen
  showQuitMessage = false,
  quitMessage     = "Ctrl+Q to quit",
  alignment       = Alignment.Left
)
```

`run` returns the model the app ended with, so a script can carry on with what the user picked.

### Resizing
You often want views that keep their size at rest, but grow and shrink when the terminal resizes.

This is why layoutz has the below functions on views.

```
view.fill                 // take the room the parent offers
view.fillWidth            // only across, e.g. a full-width header
view.fillHeight           // only down
view.fixedWidth(20)       // exactly 20 wide: padded or cut
view.fixedHeight(5)       // exactly 5 tall
sized((w, h) => view)     // built from the room it gets, redrawn on resize
view.renderIn(80, 24)     // render with 80x24 of room, like an app's view
```

```scala
def view(m: Unit): View[Unit] =
  row(
    box("nav")("home", "logs", "plots").fixedWidth(12).fill,
    box("wave")(sized(wave).fill).fill
  ).fill

def wave(w: Int, h: Int): Element = {
  val points = (0 to (w / 3.0 / 0.05 + 0.5).toInt).map(i => (i * 0.05, math.sin(i * 0.05)))
  plot(w - 6, h - 4, showOrigin = false)(Series(points, "sin").color(Color.Cyan))
}
```

<p align="center">
  <img src="https://raw.githubusercontent.com/mattlianje/layoutz/refs/heads/master/demos/sizing-mini.gif" width="600">
  <br>
  <sub><a href="examples/SizingMini.scala">SizingMini.scala</a></sub>
</p>

### Keys
```scala
/* Printable */
Key.Char(c: Char)

/* Editing */
Key.Enter
Key.Backspace
Key.Tab
Key.ShiftTab
Key.Escape
Key.Delete

/* Navigation */
Key.Up
Key.Down
Key.Left
Key.Right
Key.Home
Key.End
Key.PageUp
Key.PageDown

/* Modifiers */
Key.Ctrl(c: Char)        // Ctrl+A, Ctrl+S, etc.
Key.Unknown(code: Int)   // Unrecognized input
```

### Subscriptions

```scala
Sub.none                                           // No subscriptions
Sub.onKeyPress { case Key.Char('q') => Some(Quit)  // Keyboard input
                 case _ => None }
Sub.onFocus(name => msg)                           // Focus moved to a focusable
Sub.time.everyMs(intervalMs, msg)                  // Periodic ticks
Sub.time.everyFrame(t => msg)                      // Every frame, t in seconds, for animation
Sub.file.watch(path, onChange)                     // File changes
Sub.http.pollMs(url, intervalMs, onResponse)       // HTTP polling
Sub.batch(sub1, sub2, ...)                         // Combine multiple
```

```scala
def subscriptions(state: State) = Sub.batch(
  Sub.time.everyMs(100, Tick),
  Sub.file.watch("config.json", ConfigChanged),
  Sub.onKeyPress { case Key.Char('q') => Some(Quit); case _ => None }
)
```

`Sub.time.everyFrame` keeps time with the screen: each frame, `update` gets that frame's time, evenly spaced, and the
frame is drawn once it's applied. Subscribe only while something moves, so an idle app stops waking up:
```scala
def subscriptions(m: Model) = 
     if (m.settled) Sub.none else Sub.time.everyFrame(Frame(_))
```

** Note - you'll likely only need to reach for Sub.time.everyFrame when doing lower level animation actions.

### Commands

```scala
Cmd.none                                         // No-op (default)
Cmd.exit                                         // Exit the application
Cmd.halt(code)                                   // Exit the process with this code
Cmd.batch(cmd1, cmd2, ...)                       // Execute multiple commands
Cmd.task(expr)(toMsg)                            // Async task, result as Either
Cmd.fire(effect)                                 // Fire and forget
Cmd.afterMs(delayMs, msg)                        // One-shot delayed message
Cmd.showCursor                                   // Show terminal cursor
Cmd.hideCursor                                   // Hide terminal cursor
Cmd.setTitle(title)                              // Set terminal window title
Cmd.focus(name)                                  // Move focus to a focusable
Cmd.file.read(path, onResult)                    // Read file
Cmd.file.write(path, content, onResult)          // Write file
Cmd.file.ls(path, onResult)                      // List directory
Cmd.file.cwd(onResult)                           // Get working directory
Cmd.http.get(url, onResult, headers)             // HTTP GET
Cmd.http.post(url, body, onResult, headers)      // HTTP POST
Cmd.clipboard.read(onResult)                     // Read clipboard
Cmd.clipboard.write(content, onResult)           // Write clipboard
```

### Mouse
Mouse support usually means parsing escape codes and working out what's under the pointer.

This is why layoutz has `onClick` and `onScroll`. Put them on any view, and clicks and scrolls come back as messages.
The innermost view under the pointer that handles one gets it.

```
view.onClick(msg)               // left click
view.onScroll(notches => msg)   // wheel: +1 per notch down, -1 up
button("label", msg)            // clickable label
view.clickAt(row, col)          // what a click would send, no tty
view.scrollAt(1, row, col)      // what a wheel notch would send
```

This example is all there is to it:

```scala
import layoutz._

object MouseMini extends LayoutzApp[Int, MouseMini.Msg] {

  sealed trait Msg
  case object Inc extends Msg
  case object Dec extends Msg
  case object Reset extends Msg

  def init = (0, Cmd.none)

  def update(msg: Msg, n: Int) = msg match {
    case Inc   => n + 1
    case Dec   => n - 1
    case Reset => 0
  }

  def subscriptions(n: Int) = Sub.none

  def view(n: Int): View[Msg] =
    box("counter")(row(button("-", Dec), n.toString, button("+", Inc)))
      .onScroll(d => if (d > 0) Dec else Inc)
      .onClick(Reset)

  def main(args: Array[String]): Unit = MouseMini.run
}
```

In the gif, teal is a click and pink is a wheel notch over the number.

<p align="center">
  <img src="https://raw.githubusercontent.com/mattlianje/layoutz/refs/heads/master/demos/mouse-mini.gif" width="300">
  <br>
  <sub><a href="examples/MouseMini.scala">MouseMini.scala</a></sub>
</p>

### Focus
With several panes, you'd normally thread which one is focused through your state, and handle Tab in every `update`
and `view`. This gets tedious... fast.

This is why layoutz has `focusable`. Name a view and the runtime tracks focus for you: Tab and Shift-Tab cycle, a click
focuses. A key goes to the focused view, then to `onKey`s outside every focusable, then to your `onKeyPress`.

```
view.focusable("logs")                    // can hold the keyboard: Tab, Shift-Tab, click
view.focusStyle(_.border(Border.Double))  // only drawn while focused
view.onKey { case Key.Down => msg }       // keys while focused
Cmd.focus("logs")                         // move focus from update
Sub.onFocus(Focused(_))                   // hear about it when focus moves
view.pressKey(Key.Down, "logs")           // what a key would send, no tty
view.focusOrder                           // the Tab order
```

<details>
<summary>Code</summary>

```scala
import layoutz._

object FocusApp extends LayoutzApp[FocusApp.Model, FocusApp.Msg] {

  final case class Model(counts: Vector[Int], focus: String)

  sealed trait Msg
  final case class Add(i: Int, by: Int) extends Msg
  final case class Next(i: Int) extends Msg
  final case class Focused(name: String) extends Msg
  case object Reset extends Msg

  val names: Vector[String] = Vector("a", "b", "c")

  def init = (Model(Vector(0, 0, 0), "a"), Cmd.none)

  def update(msg: Msg, m: Model) = msg match {
    case Add(i, by)    => (m.copy(counts = m.counts.updated(i, m.counts(i) + by)), Cmd.none)
    case Next(i)       => (m, Cmd.focus(names((i + 1) % names.length)))
    case Focused(name) => (m.copy(focus = name), Cmd.none)
    case Reset         => (m.copy(counts = m.counts.map(_ => 0)), Cmd.none)
  }

  def subscriptions(m: Model) = Sub.onFocus(Focused(_))

  def pane(i: Int, n: Int): View[Msg] =
    box(names(i))(n.toString)
      .fixedWidth(10)
      .focusable(names(i))
      .focusStyle(_.color(Color.Cyan).border(Border.Double))
      .onKey {
        case Key.Up    => Add(i, 1)
        case Key.Down  => Add(i, -1)
        case Key.Enter => Next(i)
      }

  def view(m: Model): View[Msg] =
    vstack(
      row(m.counts.zipWithIndex.map { case (n, i) => pane(i, n) }: _*),
      Text(s"focus: ${m.focus}").style(Style.Dim)
    ).onKey { case Key.Char('r') => Reset }

  def main(args: Array[String]): Unit = FocusApp.run
}
```

</details>

<p align="center">
  <img src="https://raw.githubusercontent.com/mattlianje/layoutz/refs/heads/master/demos/focus-mini.gif" width="480">
  <br>
  <sub><a href="examples/FocusApp.scala">FocusApp.scala</a></sub>
</p>

And a slightly bigger one, with resizing:

<p align="center">
  <img src="https://raw.githubusercontent.com/mattlianje/layoutz/refs/heads/master/demos/focus-resize.gif" width="600">
  <br>
  <sub><a href="examples/FocusDemo.scala">FocusDemo.scala</a></sub>
</p>

### Widgets
Another common case is arrowing around a list, or scrolling through a log. The annoying part is keeping the cursor on
screen, which depends on how tall the thing ended up, and `update` has no idea.

This is why layoutz has `selectList` and `viewport`. They handle the keys, wheel and clicks, and work out their next
state when they're drawn, once the size is known. It comes back in a message, so `update` just stores it.

```
selectList(list, Moved(_), Picked(_))(draw)  // arrows, PgUp/PgDn, wheel, click; Enter picks
viewport(at, Scrolled(_))(views: _*)         // arrows, PgUp/PgDn, wheel, with a scrollbar
SelectList(Seq("api", "worker"))             // a new list
list.selected                                // Option[A]
Viewport.Bottom                              // sticks to the bottom (or Viewport.Top)
.fill, .fixedHeight(n)                       // room to scroll in
```

<details>
<summary>Code</summary>

```scala
import layoutz._

object PickerApp extends LayoutzApp[PickerApp.Model, PickerApp.Msg] {

  final case class Model(words: SelectList[String], picked: Vector[String], log: Viewport)

  sealed trait Msg
  final case class Moved(to: SelectList[String]) extends Msg
  final case class Picked(word: String) extends Msg
  final case class Scrolled(to: Viewport) extends Msg

  val nato: Seq[String] =
    ("alfa bravo charlie delta echo foxtrot golf hotel india juliett kilo lima mike november " +
      "oscar papa quebec romeo sierra tango uniform victor whiskey xray yankee zulu").split(' ').toSeq

  def init = (Model(SelectList(nato), Vector.empty, Viewport.Bottom), Cmd.none)

  def update(msg: Msg, m: Model) = msg match {
    case Moved(to)    => m.copy(words = to)
    case Picked(word) => m.copy(picked = m.picked :+ word)
    case Scrolled(to) => m.copy(log = to)
  }

  def subscriptions(m: Model) = Sub.none

  def pane(name: String, width: Int, body: View[Msg]): View[Msg] =
    box(name)(body.fill)
      .fixedWidth(width)
      .fill
      .focusable(name)
      .focusStyle(_.color(Color.Cyan).border(Border.Double))

  def pick(words: SelectList[String])(w: String): View[Msg] =
    if (words.selected.contains(w)) Text(w).style(Style.Reverse) else Text(w)

  def view(m: Model): View[Msg] =
    row(
      pane("nato", 16, selectList(m.words, Moved(_), Picked(_))(pick(m.words))),
      pane("picked", 20, viewport(m.log, Scrolled(_))(m.picked.map(Text(_)): _*))
    ).fixedHeight(9)

  def main(args: Array[String]): Unit = PickerApp.run
}
```

</details>

<p align="center">
  <img src="https://raw.githubusercontent.com/mattlianje/layoutz/refs/heads/master/demos/widgets-mini.gif" width="480">
  <br>
  <sub><a href="examples/PickerApp.scala">PickerApp.scala</a></sub>
</p>

### Popups
`overlay(base, top)` draws `top` centred over `base`, for popups and dialogs. Where it covers the base, it takes the
clicks.
```scala
overlay(
  box("app")(Seq.fill(8)("The quick brown fox jumps over the lazy dog"): _*).style(Style.Dim),
  box("Quit?")(row(button("yes", ()), button("no", ())))
).putStrLn
```

<p align="center">
  <img src="https://raw.githubusercontent.com/mattlianje/layoutz/refs/heads/master/layoutz-scala/pix/overlay-scala.png" width="600">
</p>

### Components
`mapMsg` lets a view with its own messages sit inside another:
```scala
def counter(n: Int): View[CounterMsg] = row(button("-", Dec), s" $n ", button("+", Inc))

vstack(counter(m.first).mapMsg(FirstCounter(_)), counter(m.second).mapMsg(SecondCounter(_)))
```

## Prompts

A whole Elm-style app is too much just to ask for a name or pick a file. `Ask` gives you one-shot prompts, pickers
and spinners instead:

```scala
import layoutz._

val name   = Ask.input("Name › ", placeholder = "anonymous")
val ok     = Ask.confirm("Venture on the quest?", default = true)
val realm  = Ask.choose("Choose a realm", Seq("Shire", "Rivendell", "Mirkwood"))
val packs  = Ask.chooseMany("Provisions", Seq("lembas", "pipe-weed", "rope"), limit = 3)
val riddle = Ask.write("Pose a riddle", placeholder = "All things it devours…")
val member = Ask.filter("Search > ", Seq("Bilbo", "Balin", "Dwalin", "Thorin"))
val path   = Ask.file(start = ".")
Ask.pager(longString)
val answer = Ask.spin("Awaking Smaug…") { Thread.sleep(1500); 42 }
```

<p align="center">
<img src="https://raw.githubusercontent.com/mattlianje/layoutz/refs/heads/master/demos/ask-mini.gif" width="600">
<br>
<sub><a href="examples/AskMini.scala">AskMini.scala</a></sub>
</p>

Each one just returns the result:

```scala
Ask.input(prompt, placeholder, initial)  : Option[String]
Ask.confirm(q, default)                  : Boolean
Ask.choose(prompt, items)                : Option[A]
Ask.chooseMany(prompt, items, limit)     : Option[Seq[A]]
Ask.write(prompt, placeholder)           : Option[String]
Ask.filter(prompt, items)                : Option[A]
Ask.file(start, height)                  : Option[String]
Ask.pager(content, height, lineNumbers)  : Unit
Ask.spin(label) { task }                 : A
```


## Progress bars

Wrap whatever you're looping over:

```scala
for (file <- loader("Resizing", imageFiles)) resize(file)
for (row  <- loader(rows)) insert(row)
for (line <- loader.stream("Tailing", logLines())) index(line)
```

An Iterable gets a live bar, and an Iterator (which could go on forever) gets a spinner with a running count.

Chain a style to change the look:
```
.blocks (default)
.bar
.ascii
.dots
.line
.pipes
.styled(...) (for custom bars)
```

```scala
for (id <- loader("Reindexing", docIds).ascii) reindex(id)

val crawling = loader("Crawling", urls)
  .styled(fill = '▰', empty = '▱', color = Color.BrightMagenta)
for (url <- crawling) fetch(url)
```

Every built-in style, then an endless stream:

```scala
import layoutz._

for (_ <- loader("Blocks ", 1 to 60).blocks) Thread.sleep(16)
for (_ <- loader("Dots   ", 1 to 60).dots)   Thread.sleep(16)
for (_ <- loader("Line   ", 1 to 60).line)   Thread.sleep(16)
for (_ <- loader("Pipes  ", 1 to 60).pipes)  Thread.sleep(16)
for (_ <- loader("Bar    ", 1 to 60).bar)    Thread.sleep(16)
for (_ <- loader("Ascii  ", 1 to 60).ascii)  Thread.sleep(16)

val it = Iterator.from(1).take(90)
for (_ <- loader.stream("Streaming", it).styled(spinner = SpinnerStyle.Dots)) Thread.sleep(45)
```

<p align="center">
<img src="https://raw.githubusercontent.com/mattlianje/layoutz/refs/heads/master/layoutz-scala/pix/loader-demo.gif" width="600">
<br>
<sub><a href="examples/LoaderExample.scala">LoaderExample.scala</a></sub>
</p>


## Contributing

You'll need [Mill](https://mill-build.org) and a JDK (11+).

```bash
make test
make compile
make repl
make bench   # rendering speed against JLine, Bubble Tea and ratatui, see bench/
```

API suggestions are most welcome!

## Inspiration
- [ScalaTags](https://github.com/com-lihaoyi/scalatags) by Li Haoyi
- Go's [bubbletea](https://github.com/charmbracelet/bubbletea)
- Countless templating libs via osmosis
