#!/usr/bin/env python3
"""Run a program in a pty and send it mouse events typed as text.

VHS can't use a mouse, so this sits between VHS's terminal and the program.
Typing @ROW,COL:ACTION; (0-based cells) sends a real SGR mouse report there.
ACTION is c (left click), u / d (one wheel notch up / down). Adding :TEXT
flashes " TEXT " starting at COL - 1, as it reads after the event, so the
recording shows what was hit: teal for clicks, pink for the wheel. TEXT is
put back in reverse video if it starts with ~ (a button), plain otherwise.
Everything else passes through.

Usage: mouse.py PROGRAM [ARGS...]
"""

import fcntl, os, pty, re, select, signal, struct, sys, termios, time, tty

FLASH = 0.15
FRAME_END = b"\x1b[?2026l"
COMMAND = re.compile(rb"@(\d+),(\d+):([cud])(?::([^;]+))?;")


def main():
    cols, rows = os.get_terminal_size(0)
    pid, fd = pty.fork()
    if pid == 0:
        os.execvp(sys.argv[1], sys.argv[1:])
    fcntl.ioctl(fd, termios.TIOCSWINSZ, struct.pack("HHHH", rows, cols, 0, 0))

    saved = termios.tcgetattr(0)
    tty.setraw(0)
    out = sys.stdout.buffer

    typed = b""
    pending = b""
    flash = None  # (until, row, col, label, style, restore)

    def paint(f, style=None):
        _, r, c, label, on, off = f
        return f"\x1b7\x1b[{r + 1};{c}H{style or on} {label} \x1b[0m\x1b8".encode()

    def send(r, c, action, label):
        nonlocal flash
        if action == b"c":
            os.write(fd, f"\x1b[<0;{c + 1};{r + 1}M\x1b[<0;{c + 1};{r + 1}m".encode())
        else:
            os.write(fd, f"\x1b[<{64 if action == b'u' else 65};{c + 1};{r + 1}M".encode())
        if label:
            text = label.decode()
            on = "\x1b[0;1;30;46m" if action == b"c" else "\x1b[0;1;30;45m"
            off = "\x1b[0;7m" if text.startswith("~") else "\x1b[0m"
            flash = (time.monotonic() + FLASH, r, c, text.lstrip("~"), on, off)
            out.write(paint(flash))
            out.flush()

    try:
        while True:
            ready, _, _ = select.select([0, fd], [], [], 1 / 60 if flash else None)

            if 0 in ready:
                typed += os.read(0, 1024)
                while typed:
                    at = typed.find(b"@")
                    if at:
                        os.write(fd, typed if at == -1 else typed[:at])
                        typed = b"" if at == -1 else typed[at:]
                        continue
                    m = COMMAND.match(typed)
                    if m:
                        send(int(m[1]), int(m[2]), m[3], m[4])
                        typed = typed[m.end():]
                    elif len(typed) > 16:
                        os.write(fd, typed[:1])
                        typed = typed[1:]
                    else:
                        break

            if flash and time.monotonic() >= flash[0]:
                out.write(paint(flash, flash[5]))
                out.flush()
                flash = None

            if fd in ready:
                try:
                    data = os.read(fd, 65536)
                except OSError:
                    break
                if not data:
                    break
                data = pending + data
                cut = data.rfind(FRAME_END)
                if cut == -1:
                    pending = data
                    continue
                cut += len(FRAME_END)
                data, pending = data[:cut], data[cut:]
                out.write(data + (paint(flash) if flash else b""))
                out.flush()
    finally:
        out.write(pending)
        out.flush()
        termios.tcsetattr(0, termios.TCSADRAIN, saved)
        try:
            os.kill(pid, signal.SIGTERM)
        except ProcessLookupError:
            pass
        os.waitpid(pid, 0)


if __name__ == "__main__":
    main()
