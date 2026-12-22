import java.io.InputStream;
import java.util.ArrayList;
import java.util.List;
import java.util.Properties;

import org.jline.terminal.Attributes;
import org.jline.terminal.Size;
import org.jline.terminal.Terminal;
import org.jline.terminal.TerminalBuilder;
import org.jline.utils.AttributedString;
import org.jline.utils.AttributedStringBuilder;
import org.jline.utils.AttributedStyle;
import org.jline.utils.Display;
import org.jline.utils.InfoCmp.Capability;
import org.jline.utils.NonBlockingReader;

public final class Dashboard {

  static final AttributedStyle PLAIN = AttributedStyle.DEFAULT;
  static final AttributedStyle GREEN = PLAIN.foreground(AttributedStyle.GREEN);
  static final AttributedStyle CYAN = PLAIN.foreground(AttributedStyle.CYAN);

  static int widest(List<AttributedString> lines) {
    int w = 0;
    for (AttributedString l : lines) w = Math.max(w, l.columnLength());
    return w;
  }

  static List<AttributedString> box(String title, List<AttributedString> body, AttributedStyle border) {
    int inner = Math.max(title.length(), widest(body));
    List<AttributedString> out = new ArrayList<>();
    int left = (inner + 2 - title.length()) / 2;
    String top = "─".repeat(left) + title + "─".repeat(inner + 2 - title.length() - left);
    out.add(new AttributedString("┌" + top + "┐", border));
    for (AttributedString l : body) {
      AttributedStringBuilder b = new AttributedStringBuilder();
      b.styled(border, "│ ").append(l).styled(border, " ".repeat(inner - l.columnLength()) + " │");
      out.add(b.toAttributedString());
    }
    out.add(new AttributedString("└" + "─".repeat(inner + 2) + "┘", border));
    return out;
  }

  static List<AttributedString> table(String[] headers, String[][] rows) {
    int[] w = new int[headers.length];
    for (int c = 0; c < w.length; c++) {
      w[c] = headers[c].length();
      for (String[] r : rows) w[c] = Math.max(w[c], r[c].length());
    }
    List<AttributedString> out = new ArrayList<>();
    out.add(new AttributedString(rule(w, "┌", "┬", "┐")));
    out.add(new AttributedString(cells(w, headers)));
    out.add(new AttributedString(rule(w, "├", "┼", "┤")));
    for (String[] r : rows) out.add(new AttributedString(cells(w, r)));
    out.add(new AttributedString(rule(w, "└", "┴", "┘")));
    return out;
  }

  static String rule(int[] w, String left, String mid, String right) {
    StringBuilder s = new StringBuilder(left);
    for (int c = 0; c < w.length; c++) s.append(c > 0 ? mid : "").append("─".repeat(w[c] + 2));
    return s.append(right).toString();
  }

  static String cells(int[] w, String[] row) {
    StringBuilder s = new StringBuilder("│");
    for (int c = 0; c < w.length; c++)
      s.append(' ').append(row[c]).append(" ".repeat(w[c] - row[c].length())).append(" │");
    return s.toString();
  }

  static String bar(String label, double p) {
    int filled = (int) (p * 20);
    return label + " [" + "█".repeat(filled) + "─".repeat(20 - filled) + "] " + (int) (p * 100) + "%";
  }

  static List<AttributedString> beside(List<AttributedString> left, List<AttributedString> right) {
    int w = widest(left);
    List<AttributedString> out = new ArrayList<>();
    for (int i = 0; i < Math.max(left.size(), right.size()); i++) {
      AttributedStringBuilder b = new AttributedStringBuilder();
      AttributedString l = i < left.size() ? left.get(i) : AttributedString.EMPTY;
      b.append(l).append(" ".repeat(w - l.columnLength() + 1));
      if (i < right.size()) b.append(right.get(i));
      out.add(b.toAttributedString());
    }
    return out;
  }

  static List<AttributedString> dashboard(int k) {
    String[][] rows = new String[40][];
    for (int i = 1; i <= 40; i++)
      rows[i - 1] = new String[] {"" + i, "item" + (i + k), "" + (i * k)};

    List<AttributedString> bars = new ArrayList<>();
    for (int i = 1; i <= 15; i++) bars.add(new AttributedString(bar("b" + i, ((i * k) % 100) / 100.0), GREEN));

    List<AttributedString> logs = new ArrayList<>();
    for (int j = 1; j <= 20; j++) logs.add(new AttributedString("line " + (j + k) + " lorem ipsum dolor sit amet", CYAN));

    List<AttributedString> right = box("Bars", bars, GREEN);
    right.addAll(box("Log", logs, PLAIN));
    return beside(box("Table", table(new String[] {"id", "name", "value"}, rows), PLAIN), right);
  }

  /* Draws every change, like ratatui */
  static void run(boolean busy) throws Exception {
    try (Terminal terminal = TerminalBuilder.builder().system(true).build()) {
      Attributes saved = terminal.enterRawMode();
      terminal.puts(Capability.enter_ca_mode);
      terminal.puts(Capability.cursor_invisible);
      try {
        Size size = terminal.getSize();
        Display display = new Display(terminal, true);
        display.resize(size.getRows(), size.getColumns());
        NonBlockingReader reader = terminal.reader();
        long tick = 10_000_000L;
        long nextTick = System.nanoTime() + tick;
        int k = 1;
        while (true) {
          display.update(dashboard(k), -1);
          while (true) {
            if (busy && System.nanoTime() >= nextTick) {
              k++;
              nextTick += tick;
              break;
            }
            /* 0 waits forever */
            int c = reader.read(busy ? Math.max(1, (nextTick - System.nanoTime()) / 1_000_000) : 0);
            if (c == '+') {
              k++;
              break;
            }
            if (c == 3 || c == NonBlockingReader.EOF) return;
          }
        }
      } finally {
        terminal.puts(Capability.cursor_visible);
        terminal.puts(Capability.exit_ca_mode);
        terminal.setAttributes(saved);
        terminal.flush();
      }
    }
  }

  /* 2000 warmup frames, so the JIT has compiled the hot path, then time 2000 */
  static double renderTime() {
    int sink = 0;
    for (int k = 1; k <= 2000; k++) sink += dashboard(k).size();
    int frames = 2000;
    long start = System.nanoTime();
    for (int k = 1; k <= frames; k++) sink += dashboard(k).size();
    double ms = (System.nanoTime() - start) / 1e6 / frames;
    if (sink == 42) System.out.println();
    return ms;
  }

  static String version() throws Exception {
    Properties p = new Properties();
    try (InputStream in = Terminal.class.getResourceAsStream("/META-INF/maven/org.jline/jline/pom.properties")) {
      if (in == null) return "(unknown version)";
      p.load(in);
    }
    return p.getProperty("version");
  }

  public static void main(String[] args) throws Exception {
    switch (args.length > 0 ? args[0] : "") {
      case "render" -> System.out.printf("%.4f%n", renderTime());
      case "version" -> System.out.println(version());
      case "idle" -> run(false);
      case "busy" -> run(true);
      default -> {
        System.err.println("usage: jline-dashboard render|idle|busy|version");
        System.exit(2);
      }
    }
  }
}
