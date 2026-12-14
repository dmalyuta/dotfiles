#!/usr/bin/python3 -I
"""Run a command and show its output as it comes, without the lines that say nothing.

Usage: drop-lines.py LINE... -- COMMAND [ARG...]

  LINE     A line to leave out, as it reads without its colours and the spaces around it.
  COMMAND  What to run. On a terminal, in a terminal of its own as wide as this one, so that it
           draws as it would (colours, progress bars); else with its output (both) in a pipe.

Everything else is written as soon as it is read, progress bars too: a line is held back only
while what has come of it could still be one of the LINEs, and a line drawn again in place (a
carriage return without a newline) passes as it is. Exits as the command does.

Run by install_julia in apps.sh, for what juliaup says every time it has nothing to do.
"""

import fcntl
import os
import pty
import re
import subprocess
import sys
import termios

ANSI = re.compile(rb"\x1b\[[0-9;?]*[A-Za-z]")


def main():
    if "--" not in sys.argv[1:] or sys.argv[-1] == "--":
        print(__doc__.split("\n\n")[1], file=sys.stderr)
        return 2
    at = sys.argv.index("--")
    drop, command = {line.strip() for line in sys.argv[1:at]}, sys.argv[at + 1:]
    if os.isatty(1):
        return in_terminal(command, drop)
    try:
        child = subprocess.Popen(command, stdin=subprocess.DEVNULL, stdout=subprocess.PIPE,
                                 stderr=subprocess.STDOUT)
    except OSError as e:
        print(f"drop-lines.py: {command[0]}: {e.strerror}", file=sys.stderr)
        return 127
    copy(child.stdout.fileno(), drop)
    return child.wait()


def in_terminal(command, drop):
    size = fcntl.ioctl(1, termios.TIOCGWINSZ, b"\0" * 8)
    pid, fd = pty.fork()
    if pid == 0:
        try:
            os.execvp(command[0], command)
        except OSError as e:
            print(f"drop-lines.py: {command[0]}: {e.strerror}", file=sys.stderr)
        os._exit(127)
    fcntl.ioctl(fd, termios.TIOCSWINSZ, size)
    copy(fd, drop)
    os.close(fd)
    return os.waitstatus_to_exitcode(os.waitpid(pid, 0)[1])


def copy(fd, drop):
    """Copy what fd gives to stdout, but the lines in drop."""
    out = sys.stdout.buffer
    line = b""  # what has come of the line and is not written yet
    shown = False  # whether some of the line is written already, so it is not one to drop
    cr = False  # a carriage return just came: the line's end, or the line drawn again

    def text(raw):
        return ANSI.sub(b"", raw).decode(errors="replace").strip()

    def end(ending):
        nonlocal line, shown
        if shown or text(line) not in drop:
            out.write(line + ending)
        line, shown = b"", False

    while True:
        try:
            chunk = os.read(fd, 4096)
        except OSError:  # a terminal whose command is gone
            break
        if not chunk:
            break
        for byte in chunk:
            c = bytes((byte,))
            if cr:
                cr = False
                if c == b"\n":  # (a terminal's line end: here a newline, as a terminal adds back)
                    end(b"\n")
                    continue
                # Drawn again in place: what there is so far, and on.
                out.write(line + b"\r")
                line, shown = b"", True
            if c == b"\r":
                cr = True
            elif c == b"\n":
                end(b"\n")
            else:
                line += c
        # What has come of a line that is not one to drop shows now, not at its end.
        if line and (shown or not any(d.startswith(text(line)) for d in drop)):
            out.write(line)
            line, shown = b"", True
        out.flush()
    if cr:
        out.write(line + b"\r")
    elif line:
        end(b"")
    out.flush()


if __name__ == "__main__":
    sys.exit(main())
