import java.nio.file.{Files, Path}
import scala.util.Try

/* One small bar chart, one bar per library. A NaN value draws no bar */
final case class Bar(name: String, value: Double, label: String)
final case class Chart(title: String, bars: Seq[Bar])
final case class Run(
    setup: String,
    charts: Seq[Chart],
    headers: Seq[String],
    rows: Seq[Seq[String]]
)

object Report {
  private val svgFile = "results.svg"
  private val startMarker =
    "<!-- results:start, written by `make bench`, edits in here are lost -->"
  private val endMarker = "<!-- results:end -->"

  def save(dir: Path, run: Run): Unit = {
    Files.createDirectories(dir)
    val date = java.time.LocalDate.now.toString
    val machine = describeMachine
    Files.writeString(dir.resolve(svgFile), svg(s"$date on ${machine.mkString(", ")}", run))
    val page = dir.resolve("README.md")
    val old = if (Files.exists(page)) Files.readString(page) else ""
    Files.writeString(page, splice(section(date, machine, run), old))
    println(s"\nSaved $page and ${dir.resolve(svgFile)}")
  }

  private def splice(fresh: Seq[String], old: String): String = {
    val lines = old.linesIterator.toVector
    val start = lines.indexWhere(_.startsWith("<!-- results:start"))
    val end = lines.indexWhere(_.startsWith(endMarker), start + 1)
    if (start >= 0 && end > start)
      (lines.take(start) ++ fresh ++ lines.drop(end + 1)).mkString("", "\n", "\n")
    else if (old.isEmpty) ("# Benchmarks" +: "" +: fresh).mkString("", "\n", "\n")
    else old + "\n" + fresh.mkString("", "\n", "\n")
  }

  private def section(date: String, machine: Seq[String], run: Run): Seq[String] = {
    def mdRow(cells: Seq[String]) = cells.map(_.replace("|", "\\|")).mkString("| ", " | ", " |")
    Seq(startMarker, "", s"Last run: $date", "") ++
      (machine :+ run.setup).map("- " + _) ++
      Seq("", s"![bench results]($svgFile)", "") ++
      (run.headers +: run.headers.map(_ => "---") +: run.rows).map(mdRow) ++
      Seq("", endMarker)
  }

  /* ---- SVG ---- */

  private def svg(stamp: String, run: Run): String = {
    val charts = run.charts
    val names = charts.headOption.toSeq.flatMap(_.bars.map(_.name.takeWhile(_ != ' '))).distinct
    val columns = 2
    val panelW = 440
    val gap = 32
    val top = 84
    val rowH = 24
    val barH = 16
    val mostBars = (1 +: charts.map(_.bars.size)).max
    val panelH = 26 + mostBars * rowH + 22
    val width = columns * panelW + (columns - 1) * gap
    val height = top + (charts.size + columns - 1) / columns * panelH
    val nameW = 16 + 7 * (1 +: charts.flatMap(_.bars.map(_.name.length))).max
    val barMax = panelW - nameW - 120

    def chart(i: Int, c: Chart): Seq[String] = {
      val x = (i % columns) * (panelW + gap)
      val y = top + (i / columns) * panelH
      val largest = (0.0 +: c.bars.map(_.value).filterNot(_.isNaN)).max
      /* bar j is the same library in every chart, so it keeps its colour */
      val bars = c.bars.zipWithIndex.flatMap { case (Bar(name, value, label), j) =>
        val by = y + 26 + j * rowH
        val len = if (value.isNaN || largest <= 0) 0
        else math.max(2, math.round(barMax * value / largest).toInt)
        Seq(
          textAt("name", x, by + 12, name),
          if (len > 0)
            s"""<rect class="s${j % 5 + 1}" x="${x + nameW}" y="$by" width="$len" height="$barH" rx="3"/>"""
          else "",
          textAt("muted", x + nameW + len + 6, by + 12, label)
        )
      }
      textAt("heading", x, y + 12, c.title) +:
        s"""<line class="axis" x1="${x + nameW}" y1="${y + 22}" x2="${x + nameW}" y2="${y + 26 + c
            .bars.size * rowH}"/>""" +:
        bars
    }

    (Seq(
      s"""<svg xmlns="http://www.w3.org/2000/svg" width="$width" height="$height" viewBox="0 0 $width $height" font-family="-apple-system, BlinkMacSystemFont, 'Segoe UI', Helvetica, Arial, sans-serif" font-size="12">""",
      style,
      textAt("title", 0, 18, names.mkString(" vs ") + " (lower is better)"),
      textAt("muted", 0, 38, run.setup),
      textAt("muted", 0, 56, stamp)
    ) ++ charts.zipWithIndex.flatMap { case (c, i) => chart(i, c) } :+ "</svg>").mkString(
      "",
      "\n",
      "\n"
    )
  }

  private def textAt(cls: String, x: Int, y: Int, s: String) =
    s"""<text class="$cls" x="$x" y="$y">${escapeXml(s)}</text>"""

  private def escapeXml(s: String) =
    s.flatMap {
      case '<' => "&lt;"
      case '>' => "&gt;"
      case '&' => "&amp;"
      case '"' => "&quot;"
      case c   => c.toString
    }

  private val style = """<style>
    |  .title { font-size: 15px; font-weight: 600; fill: #0b0b0b }
    |  .heading { font-weight: 600; fill: #0b0b0b }
    |  .name { fill: #0b0b0b }
    |  .muted { fill: #52514e }
    |  .axis { stroke: #c3c2b7; stroke-width: 1 }
    |  .s1 { fill: #2a78d6 } .s2 { fill: #eb6834 } .s3 { fill: #1baf7a } .s4 { fill: #6250d6 } .s5 { fill: #8a8984 }
    |  @media (prefers-color-scheme: dark) {
    |    .title, .heading, .name { fill: #f0efec }
    |    .muted { fill: #c3c2b7 }
    |    .axis { stroke: #52514e }
    |    .s1 { fill: #3987e5 } .s2 { fill: #d95926 } .s3 { fill: #199e70 } .s4 { fill: #9085e9 } .s5 { fill: #a3a29d }
    |  }
    |</style>""".stripMargin

  /* ---- Machine ---- */

  /* e.g. Seq("AMD Ryzen 7 5800X (16 threads)", "Linux 5.15.0-56-generic") */
  private def describeMachine: Seq[String] = {
    val cpuinfo = Try(Files.readAllLines(Path.of("/proc/cpuinfo"))).map(_.toArray(
      Array.empty[String]
    ).toSeq).getOrElse(Nil)
    val cpu = cpuinfo.collectFirst {
      case l if l.startsWith("model name") =>
        l.dropWhile(_ != ':').drop(1).trim.split("\\s+").mkString(" ")
    }.getOrElse("unknown CPU")
    val threads = cpuinfo.count(_.startsWith("processor"))
    val kernel = Try(scala.sys.process.Process(Seq("uname", "-r")).!!.trim).getOrElse("")
    Seq(if (threads > 0) s"$cpu ($threads threads)" else cpu) ++ Seq(s"Linux $kernel").filter(_ =>
      kernel.nonEmpty
    )
  }
}
