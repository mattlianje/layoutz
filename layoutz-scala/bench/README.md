# Benchmarks

layoutz on the JVM and on Scala Native, [JLine](https://github.com/jline/jline3),
[Bubble Tea](https://github.com/charmbracelet/bubbletea) and
[ratatui](https://github.com/ratatui/ratatui) drawing the same dashboard, as close as each
library allows ([dashboard/Dashboard.scala](dashboard/Dashboard.scala),
[jline/Dashboard.java](jline/Dashboard.java), and the Bubble Tea and ratatui programs
[layoutz-hs](../../layoutz-hs/bench) measures). How it is measured:
[harness/Main.scala](harness/Main.scala).

This is not here to "dunk" on anyone. They are mature and well tuned, which is what makes them
good lighthouses: fixed points to steer by as we optimize the layoutz runtime.

`make bench` (Linux only) re-runs everything and rewrites the chart and the table below. Lower
is better everywhere.

<!-- results:start, written by `make bench`, edits in here are lost -->

Last run: 2026-12-21

- Intel(R) Core(TM) i7-8650U CPU @ 1.90GHz (8 threads)
- Linux 5.15.0-56-generic
- Dashboard on a 200x60 terminal: 40-row table, 15 bars, 20-line log

![bench results](results.svg)

|  | render | idle CPU | key -> screen (p50 / p90) | busy CPU | busy output | mem idle / busy peak |
| --- | --- | --- | --- | --- | --- | --- |
| layoutz JVM 17 | 0.09 ms | 0.2% | 2.7 / 3.0 ms | 11.8% | 104 KiB/s | 103.3 / 159.0 MiB |
| layoutz Native | 0.14 ms | 0.0% | 2.0 / 2.2 ms | 9.2% | 104 KiB/s | 28.0 / 28.4 MiB |
| jline 3.30.6 | 0.14 ms | 0.4% | 2.7 / 2.9 ms | 11.0% | 287 KiB/s | 137.3 / 217.9 MiB |
| bubbletea v2.1.1 | 1.87 ms | 1.4% | 28.4 / 36.2 ms | 70.0% | 143 KiB/s | 17.1 / 18.4 MiB |
| ratatui v0.30.2 | 0.19 ms | 0.0% | 2.1 / 2.3 ms | 21.6% | 196 KiB/s | 3.5 / 3.6 MiB |

<!-- results:end -->
