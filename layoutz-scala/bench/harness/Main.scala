import java.nio.file.Path

final case class Subject(name: String, program: String)

final case class Results(
    renderMs: Double,
    idleCpu: Double, /* fraction of one core */
    latencyMs: Seq[Double],
    busyCpu: Double,
    outputKiB: Double, /* per second */
    idleMem: Memory,
    busyMem: Memory
)

object Main {
  private val known = Seq("layoutz", "layoutz-native", "jline", "bubbletea", "ratatui")

  def main(args: Array[String]): Unit = {
    def parse(
        rest: List[String],
        programs: Seq[(String, String)],
        out: String
    ): Option[(Seq[(String, String)], String)] =
      rest match {
        case Nil                    => Some((programs, out))
        case "--out" :: dir :: more => parse(more, programs, dir)
        case flag :: path :: more if known.contains(flag.drop(2)) =>
          parse(more, programs :+ (flag.drop(2) -> path), out)
        case _ => None
      }
    parse(args.toList, Nil, "bench") match {
      case Some((programs, out)) => benchmark(programs, Path.of(out))
      case None =>
        System.err.println(
          s"usage: layoutz-bench ${known.map(n => s"[--$n BIN]").mkString(" ")} [--out DIR]"
        )
        sys.exit(1)
    }
  }

  private def subject(flag: String, program: String): Subject = {
    val version = scala.sys.process.Process(Seq(program, "version")).!!.trim
    Subject(s"${flag.takeWhile(_ != '-')} $version", program)
  }

  /* The JVM ones keep JIT-compiling for some 10 s of busy drawing, and an idle one never gets
   * there on its own: measure them settled, as an app is once it's been used a little */
  private val startup = 15.0
  private val warmupKeys = 300

  private def measure(s: Subject): Results = {
    def step(what: String) = { print(s"$what... "); Console.flush() }

    step("render")
    val rendered = scala.sys.process.Process(Seq(s.program, "render")).!!.trim.toDouble

    step("idle")
    val (idle, latencies, idleMem) = Session(s.program, "idle") { t =>
      t.drain(1)
      (1 to warmupKeys).foreach { _ => t.press("+"); t.drain(0.01) }
      t.drain(2)
      val idle = cpuDuring(t)(t.drain(5))
      val latencies = Seq.fill(40)(keypressLatency(t)).flatten
      (idle, latencies, t.memory)
    }

    step("busy")
    val (busy, output, busyMem) = Session(s.program, "busy") { t =>
      t.drain(startup)
      val before = t.bytesWritten
      val start = Session.seconds()
      val busy = cpuDuring(t)(t.drain(5))
      val end = Session.seconds()
      (busy, (t.bytesWritten - before) / 1024.0 / (end - start), t.memory)
    }

    println("done")
    Results(rendered, idle, latencies, busy, output, idleMem, busyMem)
  }

  private def cpuDuring(t: Session)(action: => Unit): Double = {
    val (cpu0, t0) = (t.cpuSeconds, Session.seconds())
    action
    (t.cpuSeconds - cpu0) / (Session.seconds() - t0)
  }

  /* ms from pressing + to the first byte back */
  private def keypressLatency(t: Session): Option[Double] = {
    t.drain(0.1) /* let the last frame finish */
    val start = Session.seconds()
    t.press("+")
    val answered = t.waitForOutput(1)
    val end = Session.seconds()
    t.drain(0.05)
    if (answered) Some((end - start) * 1000) else None
  }

  private def benchmark(programs: Seq[(String, String)], out: Path): Unit = {
    val results = programs.map { case (flag, program) =>
      val s = subject(flag, program)
      print(s"${s.name}: ")
      s.name -> measure(s)
    }
    println()
    println(report(results))
    Report.save(out, Run(setup, charts(results), headers, tableRows(results)))
    known.filterNot(programs.map(_._1).contains).foreach { name =>
      println(s"\n$name was not measured, `make bench` builds it: ${needs(name)}")
    }
  }

  private def needs(name: String) = name match {
    case "layoutz-native" => "needs clang for Scala Native"
    case "bubbletea"      => "needs Go 1.21+ (GO=... to pick one)"
    case "ratatui"        => "needs cargo (CARGO=... to pick one)"
    case _                => "see the mill error above"
  }

  private def report(results: Seq[(String, Results)]): String = {
    import layoutz._
    layout(
      setup,
      br,
      table(headers.map(Text(_)), tableRows(results).map(_.map(Text(_)))),
      br,
      ul(notes.map(Text(_)): _*)
    ).render
  }

  private val setup =
    s"Dashboard on a ${Session.cols}x${Session.rows} terminal: 40-row table, 15 bars, 20-line log"

  private val headers =
    Seq(
      "",
      "render",
      "idle CPU",
      "key -> screen (p50 / p90)",
      "busy CPU",
      "busy output",
      "mem idle / busy peak"
    )

  private def tableRows(results: Seq[(String, Results)]): Seq[Seq[String]] =
    results.map { case (name, r) =>
      Seq(
        name,
        f"${r.renderMs}%.2f ms",
        percent(r.idleCpu),
        f"${quantile(0.5, r.latencyMs)}%.1f / ${quantile(0.9, r.latencyMs)}%.1f ms",
        percent(r.busyCpu),
        f"${r.outputKiB}%.0f KiB/s",
        f"${r.idleMem.residentMiB}%.1f / ${r.busyMem.peakMiB}%.1f MiB"
      )
    }

  /* One chart per table column */
  private def charts(results: Seq[(String, Results)]): Seq[Chart] = {
    def panel(title: String)(f: Results => (Double, String)) =
      Chart(title, results.map { case (name, r) => val (v, label) = f(r); Bar(name, v, label) })
    Seq(
      panel("render, ms per frame")(r => (r.renderMs, f"${r.renderMs}%.2f ms")),
      panel("idle CPU, % of one core")(r => (r.idleCpu * 100, percent(r.idleCpu))),
      panel("keypress -> screen, ms (p50)") { r =>
        val p50 = quantile(0.5, r.latencyMs)
        (p50, f"$p50%.1f ms (p90 ${quantile(0.9, r.latencyMs)}%.1f)")
      },
      panel("busy CPU, % of one core")(r => (r.busyCpu * 100, percent(r.busyCpu))),
      panel("busy output, KiB/s")(r => (r.outputKiB, f"${r.outputKiB}%.0f KiB/s")),
      panel("memory, MiB (busy peak)")(r => (r.busyMem.peakMiB, f"${r.busyMem.peakMiB}%.1f MiB"))
    )
  }

  private val notes = Seq(
    "render: one frame to the screen model each runtime diffs (layoutz and ratatui: cells, JLine: attributed lines, Bubble Tea: text)",
    "render on the JVM: 2000 warmup frames before the 2000 timed ones, so it is JIT-compiled",
    "idle CPU: nothing changing",
    "key -> screen: keypress to first byte of the next frame",
    "busy: model changes every 10ms, output is bytes the terminal has to parse",
    "busy: layoutz and Bubble Tea draw at most 60 fps, JLine and ratatui draw every change (~100 fps)",
    s"JVM warm-up is left out: key -> screen comes after $warmupKeys key presses, busy starts ${startup.toInt}s in (until then the JIT adds 20-40% busy CPU)",
    "mem: RSS incl. runtime and binary (the JVM's heap is sized by its defaults), peak is the high-water mark while busy",
    "CPU is % of one core, multi-threaded programs (JVM, Go) can go over 100%"
  )

  private def percent(x: Double) = f"${x * 100}%.1f%%"

  private def quantile(q: Double, xs: Seq[Double]): Double =
    if (xs.isEmpty) Double.NaN else xs.sorted.apply(math.min(xs.size - 1, (q * xs.size).toInt))
}
