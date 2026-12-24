#!/usr/bin/env python3
"""Run a setup script in a terminal-in-the-terminal, under a progress bar.

Usage: tui.py --script FILE [--dotfiles DIR] [--log FILE] -- COMMAND...

Drawn in place below what the terminal already shows: a spinner and the current step, a bar of how
far through the steps the script is, and a box with the tail of the command's output. The command
runs in a pseudo-terminal the size of that box, so prompts, progress bars and colors work as usual,
and keys go to it while it waits for input. pyte keeps the box's screen.

The lines that leave the box are kept, and the box scrolls back through them: by the mouse wheel,
PageUp and PageDown and Shift+Up and Shift+Down at any time, and by the arrow keys and vim's keys
(j/k, d/u and Ctrl+D/Ctrl+U for half a page, D/U and Ctrl+F/Ctrl+B for a page, gg and G) unless
the command is waiting for input (see `prompting`). Only then does it get the keys: otherwise
those that don't scroll do nothing, but for Ctrl+C, which always stops it. While the box is
scrolled back it has all the keys but Ctrl+C, and q, ESC or G go back to the end.

Text in the box is selected with the mouse: dragged over with the left button held, it is
highlighted, and put on the clipboard when the button is let go, which the box's bottom right
corner says for a moment. Dragged past the box's top or bottom, the box scrolls. A click takes the
highlight away. (The terminal's own selection, which the mouse reports that the wheel needs keep
from working, is still there with Shift held.)

The steps come from `step [WEIGHT] "Description"` lines (see scripts/functions.sh), read in order
from FILE and from the scripts it runs as `bash "$dotfiles"/scripts/NAME`, which are read from DIR.
WEIGHT is the step's rough share of the time, 1 by default. At run time, `step` appends "step
Description" to the file named by $PROVISION_STATUS, `steps_done` appends "done", `failed`
appends "failed Message", `note` appends "note Message" and `reboot_for` appends "reboot Reason",
for the lists of errors, of notes and of what needs a reboot left on screen at the end. A step that doesn't
run is skipped over.

Without a terminal or pyte, it just runs the command.

Author: Danylo Malyuta, 2026.
"""

import argparse
import base64
import collections
import fcntl
import os
import pty
import re
import select
import shutil
import signal
import struct
import subprocess
import sys
import tempfile
import termios
import time
import tty

try:
    import pyte
    import pyte.graphics
    from wcwidth import wcswidth  # pyte's own dependency
except ImportError:
    pyte = None

STEP = re.compile(r'(?:^|&&|\|\||;|\bthen)\s*step\s+(?:(\d+)\s+)?"([^"$`]+)"')
CALL = re.compile(r'\bbash\s+"\$dotfiles"/scripts/([\w./-]+)')
SGR = re.compile(r"(\x1b\[[0-9;]*m)")
SPINNER = "⠋⠙⠹⠸⠼⠴⠦⠧⠇⠏"
EIGHTHS = " ▏▎▍▌▋▊▉"
FPS = 30
SCROLL_FPS = 60  # While the box glides to where it was scrolled to.
HISTORY = 20000  # Lines kept to scroll back through.

# Colors of the frame: the bar's fill (bright blue, like `say`), its track, the box border.
BAR = "\x1b[94m"
TRACK = "\x1b[48;5;236m"
BORDER = "\x1b[90m"
BOLD = "\x1b[1m"
RED = "\x1b[1;91m"
GREEN = "\x1b[1;92m"
YELLOW = "\x1b[1;93m"
BLUE = "\x1b[1;94m"
RESET = "\x1b[0m"
REVERSE = "\x1b[7m"  # Selected text.
NOTE_SECONDS = 2.0  # How long the box says that the selection was copied.
# The display is redrawn by moving the cursor up as many lines as it drew, so a line the terminal
# wraps would shift it down a line for good, leaving its old first line behind. That happens when
# the terminal counts a character wider than pyte did. So autowrap is off while drawing, and a line
# too wide is cut at the edge instead.
NOWRAP = "\x1b[?7l"
WRAP = "\x1b[?7h"


# --------------------------------------------------------------------------------------------------
# The plan of steps.
# --------------------------------------------------------------------------------------------------


def plan_steps(path, dotfiles, depth=0):
    """(description, weight) of each step of the script at `path`, in the order they run."""
    try:
        with open(path) as f:
            lines = f.read().splitlines()
    except OSError:
        return []
    steps = []
    for line in lines:
        if line.lstrip().startswith("#"):
            continue
        if m := STEP.search(line):
            steps.append((m[2], int(m[1] or 1)))
        elif (m := CALL.search(line)) and depth < 3:
            steps += plan_steps(os.path.join(dotfiles, "scripts", m[1]), dotfiles, depth + 1)
    return steps


class Progress:
    def __init__(self, steps):
        self.steps = steps
        self.total = sum(w for _, w in steps) or 1
        self.starts = []
        at = 0
        for _, w in steps:
            self.starts.append(at)
            at += w
        self.index = -1
        self.target = 0.0
        self.shown = 0.0
        self.description = "Starting"

    def step(self, description):
        self.description = description
        # The next step with this description, so repeated ones count in order.
        for i in range(self.index + 1, len(self.steps)):
            if self.steps[i][0] == description:
                self.index = i
                self.target = self.starts[i] / self.total
                return

    def finish(self, description):
        self.description = description
        self.target = 1.0

    def animate(self, dt):
        """Glide the shown fraction toward the target."""
        self.shown += (self.target - self.shown) * min(1.0, dt * 6)
        if abs(self.target - self.shown) < 0.0005:
            self.shown = self.target


# --------------------------------------------------------------------------------------------------
# Drawing.
# --------------------------------------------------------------------------------------------------


def color_codes():
    """SGR codes for pyte's color names, and for the hex values of the 16 palette colors, so those
    stay in the terminal's own palette."""
    g = pyte.graphics
    fg = {name: str(code) for code, name in {**g.FG_ANSI, **g.FG_AIXTERM}.items()}
    bg = {name: str(code) for code, name in {**g.BG_ANSI, **g.BG_AIXTERM}.items()}
    palette = {hexval: i for i, hexval in reversed(list(enumerate(g.FG_BG_256[:16])))}
    return fg, bg, palette, {}


def sgr(char, codes):
    key = tuple(char[1:])
    if key not in codes[3]:
        codes[3][key] = make_sgr(char, codes)
    return codes[3][key]


def make_sgr(char, codes):
    fg_names, bg_names, palette, _ = codes
    out = ["0"]
    if char.bold:
        out.append("1")
    if char.italics:
        out.append("3")
    if char.underscore:
        out.append("4")
    if char.blink:
        out.append("5")
    if char.reverse:
        out.append("7")
    if char.strikethrough:
        out.append("9")
    for value, names, base in ((char.fg, fg_names, "38"), (char.bg, bg_names, "48")):
        if value == "default":
            continue
        if value in names:
            out.append(names[value])
        elif value in palette:
            out.append(f"{base};5;{palette[value]}")
        elif re.fullmatch(r"[0-9a-fA-F]{6}", value):
            r, g, b = (int(value[i : i + 2], 16) for i in (0, 2, 4))
            out.append(f"{base};2;{r};{g};{b}")
    return "\x1b[" + ";".join(out) + "m"


def render_row(row, columns, codes):
    """One line of the box's screen, with its colors."""
    out, last = [], None
    for x in range(columns):
        char = row[x]
        if char.data == "":  # The second half of a wide character.
            continue
        style = sgr(char, codes)
        if style != last:
            out.append(style)
            last = style
        # pyte puts a wide character in the last column, where a terminal would wrap it to the
        # next line, and the line would be a column too wide.
        if x == columns - 1 and wcswidth(char.data) > 1:
            out.append(" ")
        else:
            out.append(char.data)
    out.append(RESET)
    return "".join(out)


def fit(text, columns, width):
    """A line rendered `columns` wide, as `width` wide: for the lines kept from before a resize."""
    if columns <= width:
        return text + " " * (width - columns)
    out, used = [], 0
    for part in SGR.split(text):
        if part.startswith("\x1b"):
            out.append(part)
            continue
        for char in part:
            wide = max(wcswidth(char), 0)
            if used + wide > width:
                break
            out.append(char)
            used += wide
    return "".join(out) + RESET + " " * (width - used)


def highlight(line, start, end):
    """The rendered `line` with its cells from `start` up to `end` in reverse video: selected."""
    out, used, on, style = [], 0, False, RESET
    for part in SGR.split(line):
        if part.startswith("\x1b"):
            style = part
            out.append(part)
            if on:  # Every style starts by resetting the one before.
                out.append(REVERSE)
            continue
        for char in part:
            if not on and start <= used < end:
                out.append(REVERSE)
                on = True
            elif on and used >= end:
                out.append(style)
                on = False
            out.append(char)
            used += max(wcswidth(char), 0)
    if on:
        out.append(RESET)
    return "".join(out)


def cut(text, start, end):
    """The characters of the plain `text` that are in its cells from `start` up to `end`."""
    out, used = [], 0
    for char in text:
        if start <= used < end:
            out.append(char)
        used += max(wcswidth(char), 0)
    return "".join(out)


def cells(text):
    """How many cells the plain `text` is wide."""
    return sum(max(wcswidth(char), 0) for char in text)


def copy(text, write):
    """Put `text` on the clipboard: through the terminal (OSC 52), which reaches the desktop over
    SSH too, and with the desktop's own tool where there is one, for a terminal that doesn't take
    that."""
    write("\x1b]52;c;" + base64.b64encode(text.encode()).decode() + "\x07")
    if os.environ.get("SSH_CONNECTION"):
        return
    tools = (("WAYLAND_DISPLAY", ["wl-copy"]), ("DISPLAY", ["xclip", "-selection", "clipboard"]))
    for display, tool in tools:
        if os.environ.get(display) and shutil.which(tool[0]):
            try:
                subprocess.run(tool, input=text.encode(), timeout=2,
                               stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
            except (OSError, subprocess.TimeoutExpired):
                pass
            return


def bar(fraction, width):
    """A bar `width` cells wide, filled to `fraction` in eighths of a cell."""
    eighths = round(fraction * width * 8)
    full, part = divmod(eighths, 8)
    full = min(full, width)
    cells = "█" * full
    if full < width:
        cells += EIGHTHS[part] + " " * (width - full - 1)
    return f"{BAR}{TRACK}{cells}{RESET}"


class Layout:
    """Where everything goes on a terminal of `rows` x `cols`."""

    def __init__(self, rows, cols):
        self.rows, self.cols = rows, cols
        self.box_top = 2  # 0-based: description, bar, then the box.
        self.box_height = max(5, min(rows * 3 // 4, rows - self.box_top))
        self.inner_lines = self.box_height - 2
        self.inner_cols = max(10, cols - 4)


def header(progress, layout, frame, state):
    cols = layout.cols
    if state == "running":
        icon = f"{BAR}{SPINNER[frame % len(SPINNER)]}{RESET}"
    elif state == "done":
        icon = f"{GREEN}✓{RESET}"
    else:
        icon = f"{RED}✗{RESET}"
    # The percentage sits left of the bar, its "%" under the icon, so the bar starts under the
    # description.
    percent = int(progress.shown * 100)
    width = max(5, cols - 7)
    description = progress.description[: cols - 6]
    style = RED if state == "failed" else BOLD
    line1 = f"   {icon} {style}{description}{RESET}"
    line2 = f"{percent:3d}% {bar(progress.shown, width)}"
    return line1, line2


class Rows:
    """The box's screen lines, rendered again only once pyte marks them changed."""

    def __init__(self, screen, codes):
        self.screen, self.codes, self.cache = screen, codes, {}

    def get(self, y):
        screen = self.screen
        if screen.dirty:
            for d in screen.dirty:
                self.cache.pop(d, None)
            screen.dirty.clear()
        if y not in self.cache:
            self.cache[y] = render_row(screen.buffer[y], screen.columns, self.codes)
        return self.cache[y]

    def clear(self):
        self.cache.clear()


def box_lines(body, layout, title, note=""):
    """The box around the lines `body`: the `title` at its top left, and a `note`, if any, at its
    bottom right."""
    width = layout.cols - 2
    # Three dashes, so that the title starts under the step's description and the bar.
    label = f"─── {title} " if len(title) + 6 < width else ""
    top = f"{BORDER}╭{label}{'─' * (width - len(label))}╮{RESET}"
    if note and len(note) + 6 < width:
        dashes = "─" * (width - len(note) - 5)
        bottom = f"{BORDER}╰{dashes}{RESET} {GREEN}{note}{RESET} {BORDER}───╯{RESET}"
    else:
        bottom = f"{BORDER}╰{'─' * width}╯{RESET}"
    side = f"{BORDER}│{RESET}"
    return [top, *(f"{side} {line} {side}" for line in body), bottom]


# --------------------------------------------------------------------------------------------------
# Scrolling back.
# --------------------------------------------------------------------------------------------------


class Scroll:
    """How many lines above its end the box shows: `shown`, gliding to `target`."""

    def __init__(self):
        self.history = collections.deque(maxlen=HISTORY)  # (rendered line, its width)
        self.dropped = 0  # Lines that were kept and no longer are: the oldest, past HISTORY.
        self.target = self.shown = 0

    def keep(self, line, columns):
        """A line has left the box's screen. A scrolled view stays on the lines it shows."""
        if len(self.history) == self.history.maxlen:
            self.dropped += 1
        self.history.append((line, columns))
        if self.target:
            self.target += 1
            self.shown += 1
        self.clamp()

    def clamp(self):
        self.target = max(0, min(self.target, len(self.history)))
        self.shown = max(0, min(self.shown, len(self.history)))

    def move(self, lines):
        self.target += lines
        self.clamp()

    def animate(self, dt):
        """A step of the glide, at least a line long. Returns whether the view moved."""
        gap = self.target - self.shown
        if not gap:
            return False
        step = max(1, min(abs(gap), round(abs(gap) * min(1.0, dt * 20))))
        self.shown += step if gap > 0 else -step
        return True

    def first(self):
        """The number of the box's first line, counting all the lines it ever showed from 0: a
        line keeps its number as it moves up the box and out of it."""
        return self.dropped + len(self.history) - self.shown

    def line(self, n, rows, layout):
        """The line of that number as it shows in the box, None if it isn't kept any more."""
        i = n - self.dropped
        if i < 0 or i >= len(self.history) + rows.screen.lines:
            return None
        if i < len(self.history):
            return fit(*self.history[i], layout.inner_cols)
        return rows.get(i - len(self.history))

    def view(self, rows, layout):
        """The lines in the box."""
        first = self.first()
        return [self.line(n, rows, layout) for n in range(first, first + layout.inner_lines)]


# The keys, as the terminal sends them: one key, escape sequence or mouse report at a time.
KEY = re.compile(rb"\x1b\[<[0-9;]*[Mm]|\x1b\[[0-9;?]*[ -/]*[@-~]|\x1bO.|.", re.S)
# What each scrolls by: a direction (up is 1) and "line", "wheel", "half", "page" or "all".
KEYS = {
    b"k": (1, "line"), b"\x1b[A": (1, "line"), b"\x1bOA": (1, "line"),
    b"j": (-1, "line"), b"\x1b[B": (-1, "line"), b"\x1bOB": (-1, "line"),
    b"u": (1, "half"), b"\x15": (1, "half"),
    b"d": (-1, "half"), b"\x04": (-1, "half"),
    b"U": (1, "page"), b"\x02": (1, "page"),
    b"D": (-1, "page"), b"\x06": (-1, "page"),
    b"G": (-1, "all"),
}
# Keys the command has no use for, which scroll even while it waits for input: Shift+Up and
# Shift+Down, PageUp and PageDown, Home and End.
ALWAYS = {
    b"\x1b[1;2A": (1, "line"), b"\x1b[1;2B": (-1, "line"),
    b"\x1b[5~": (1, "page"), b"\x1b[6~": (-1, "page"),
    b"\x1b[H": (1, "all"), b"\x1b[1~": (1, "all"), b"\x1bOH": (1, "all"),
    b"\x1b[F": (-1, "all"), b"\x1b[4~": (-1, "all"), b"\x1bOF": (-1, "all"),
}
# Reports of the mouse's buttons and wheel, of its motion while a button is held (for selecting),
# and those in the form that has no limit to the columns.
MOUSE_ON = "\x1b[?1000h\x1b[?1002h\x1b[?1006h"
MOUSE_OFF = "\x1b[?1006l\x1b[?1002l\x1b[?1000l"
# The terminal's answer to being asked where the cursor is: its row and column, from 1.
CURSOR_AT = re.compile(rb"\x1b\[(\d+);(\d+)R")
# The number of the read system call, for `prompting`.
READ_SYSCALL = {"x86_64": "0", "aarch64": "63"}


def prompting(master, child):
    """Whether the command is waiting for the user to type something, as far as can be told: then
    the keys are its own, rather than for scrolling.

    It is when the terminal doesn't echo (a password), or a process in its foreground is in a
    read of it (bash's `read`). In doubt it is, except under sudo, which takes the terminal over
    to run its command in one of its own, where what that reads can't be seen: a question asked
    there, other than sudo's own for the password, gets no answer."""
    try:
        lflag = termios.tcgetattr(master)[3]
    except termios.error:
        return True
    cooked = bool(lflag & termios.ICANON)
    if cooked and not lflag & termios.ECHO:
        return True
    read = READ_SYSCALL.get(os.uname().machine)
    if read is None:
        return True

    def stat(pid):
        """Its command name, process group, terminal and that terminal's foreground group."""
        with open(f"/proc/{pid}/stat") as f:
            text = f.read()
        fields = text[text.rindex(")") + 2 :].split()
        return text[text.index("(") + 1 : text.rindex(")")], fields[2], fields[4], fields[5]

    try:
        terminal = stat(child)[2]
    except (OSError, ValueError, IndexError):
        return True
    sudo = False
    for pid in filter(str.isdigit, os.listdir("/proc")):
        try:
            name, group, tty, foreground = stat(pid)
            if tty != terminal or group != foreground:
                continue
            sudo = sudo or name == "sudo"
            with open(f"/proc/{pid}/syscall") as f:
                call = f.read().split()
            if call[0] == read and os.readlink(f"/proc/{pid}/fd/{int(call[1], 16)}").startswith(
                ("/dev/pts/", "/dev/tty")
            ):
                return True
        except (OSError, ValueError, IndexError):
            continue
    return not cooked and not sudo


# --------------------------------------------------------------------------------------------------
# Running the command.
# --------------------------------------------------------------------------------------------------


def terminal_size():
    try:
        cols, rows = os.get_terminal_size(sys.stdout.fileno())
    except OSError:
        cols, rows = 80, 24
    return rows, cols


def set_size(fd, rows, cols):
    fcntl.ioctl(fd, termios.TIOCSWINSZ, struct.pack("HHHH", rows, cols, 0, 0))


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--script", required=True)
    parser.add_argument("--dotfiles", default="")
    parser.add_argument("--log", default=os.path.expanduser("~/.cache/provision.log"))
    parser.add_argument("--title", default="Console output")
    parser.add_argument("command", nargs="+")
    args = parser.parse_args()

    if pyte is None or not (sys.stdin.isatty() and sys.stdout.isatty()):
        os.execvp(args.command[0], args.command)

    progress = Progress(plan_steps(args.script, args.dotfiles))

    status_fd, status_path = tempfile.mkstemp(prefix="provision-status-")
    os.close(status_fd)
    os.makedirs(os.path.dirname(args.log), exist_ok=True)
    # The output as it showed, in plain text: each line once it leaves the box's screen, and at the
    # end the lines still on it. Only for the user: it has the answers to the script's questions.
    log = open(os.open(args.log, os.O_WRONLY | os.O_CREAT | os.O_TRUNC, 0o600), "w")
    os.chmod(args.log, 0o600)

    def log_row(row, columns):
        log.write("".join(row[x].data for x in range(columns)).rstrip() + "\n")

    codes = color_codes()
    scroll = Scroll()

    def leave(row, columns):
        """A line leaves the top of the box's screen: into the log, and kept to scroll back to."""
        log_row(row, columns)
        scroll.keep(render_row(row, columns, codes), columns)

    layout = Layout(*terminal_size())
    pid, master = pty.fork()
    if pid == 0:
        set_size(0, layout.inner_lines, layout.inner_cols)
        os.environ["PROVISION_STATUS"] = status_path
        # What pyte emulates, rather than the outer terminal, whose own sequences it may not know.
        os.environ["TERM"] = "xterm-256color"
        # No Ctrl+Z: it would stop the command with no shell around to resume it.
        attrs = termios.tcgetattr(0)
        attrs[6][termios.VSUSP] = 0
        termios.tcsetattr(0, termios.TCSANOW, attrs)
        try:
            os.execvp(args.command[0], args.command)
        finally:
            os._exit(127)

    class Screen(pyte.Screen):
        # Answers to the command's queries, like the cursor position.
        def write_process_input(self, data):
            os.write(master, data.encode())

        # A new line at the bottom scrolls the top one off the screen.
        def index(self):
            top, bottom = self.margins or (0, self.lines - 1)
            if self.cursor.y == bottom and top == 0:
                leave(self.buffer[0], self.columns)
            super().index()

        # A shorter screen drops lines from the top.
        def resize(self, lines=None, columns=None):
            for y in range(max(0, self.lines - (lines or self.lines))):
                leave(self.buffer[y], self.columns)
            super().resize(lines, columns)
            # pyte leaves the cursor on its old line, which may now be below the screen: the next
            # line would then overwrite the last instead of scrolling.
            self.cursor.y = min(self.cursor.y, self.lines - 1)

        def used_lines(self):
            """Down to the last line with something on it."""
            return max((y + 1 for y in range(self.lines)
                        if "".join(c.data for c in self.buffer[y].values()).strip()), default=0)

    screen = Screen(layout.inner_cols, layout.inner_lines)
    stream = pyte.ByteStream(screen)
    rows = Rows(screen, codes)
    set_size(master, layout.inner_lines, layout.inner_cols)

    resized = False

    def on_winch(*_):
        nonlocal resized
        resized = True

    signal.signal(signal.SIGWINCH, on_winch)
    # Closing the terminal or killing this hangs up the command too, as it would without this.
    def on_hangup(sig, _):
        try:
            os.kill(pid, signal.SIGHUP)
        except ProcessLookupError:
            pass
        sys.exit(128 + sig)

    for sig in (signal.SIGHUP, signal.SIGTERM):
        signal.signal(sig, on_hangup)

    stdin = sys.stdin.fileno()
    saved = termios.tcgetattr(stdin)
    out = sys.stdout.buffer

    def write(text):
        out.write(text.encode())
        out.flush()

    status = open(status_path)
    partial = ""
    failures = []
    notes = []
    reboots = []

    def read_status():
        nonlocal partial
        partial += status.read()
        *lines, partial = partial.split("\n")
        for line in lines:
            if line.startswith("step "):
                progress.step(line[5:])
            elif line.startswith("failed "):
                failures.append(line[7:])
            elif line.startswith("note "):
                notes.append(line[5:])
            elif line.startswith("reboot "):
                reboots.append(line[7:])
            elif line == "done":
                progress.finish("Done")

    # The display is drawn in place, below the terminal's earlier output, so it moves the cursor
    # only relative to where it left it: `at` lines below the display's first.
    at = 0
    # The mouse is reported by the terminal's rows, so for it the row of the display's first line
    # is needed, from 1: None until the terminal has said where the cursor is, which it is asked
    # after the first draw and after a resize (`locate`). `asked` has the `at` of each time it was
    # asked and hasn't answered yet.
    top_row = None
    locate = True
    asked = collections.deque()
    # The text selected in the box, None without any: where the mouse was pressed (`anchor`) and
    # where it is now (`head`), each a line's number (see Scroll.first) and a cell of it, and
    # whether the button is still down (`held`).
    selection = None
    note = None  # What the box's bottom right corner says, and until when on time.monotonic().

    def to_top():
        return (f"\x1b[{at}A" if at else "") + "\r"

    def selected(n):
        """The cells of line number n that are selected, from one up to another: None if none."""
        if selection is None:
            return None
        (first, start), (last, end) = sorted((selection["anchor"], selection["head"]))
        if not first <= n <= last:
            return None
        return (start if n == first else 0, end + 1 if n == last else layout.inner_cols)

    def selected_text():
        (first, _), (last, _) = sorted((selection["anchor"], selection["head"]))
        lines = []
        for n in range(first, last + 1):
            line = scroll.line(n, rows, layout)
            if line is not None:
                lines.append(cut(SGR.sub("", line), *selected(n)).rstrip())
        return "\n".join(lines)

    def under(x, y):
        """What of the box is under the mouse at the terminal's column x and row y: the line's
        number and the cell, the nearest ones if the mouse is outside the box, and whether it is
        above the box's lines (-1), below them (1) or neither (0)."""
        row = y - top_row - (layout.box_top + 1)
        off = -1 if row < 0 else 1 if row >= layout.inner_lines else 0
        row = max(0, min(row, layout.inner_lines - 1))
        return (scroll.first() + row, max(0, min(x - 3, layout.inner_cols - 1))), off

    def mouse(button, x, y, down):
        """A report of the mouse: the wheel scrolls, the left button selects."""
        nonlocal selection, note, box_changed
        wheel = max(1, min(3, layout.inner_lines))
        button &= ~28  # Whichever of Shift, Alt and Ctrl is held.
        if button in (64, 65):
            if down:
                scroll.move(wheel if button == 64 else -wheel)
            return
        if top_row is None or button not in (0, 32):
            return
        where, off = under(x, y)
        box_changed = True
        if not down:  # Let go: what is selected goes to the clipboard. A click selects nothing.
            if selection is not None and selection["held"]:
                selection["held"] = False
                text = selected_text() if selection["anchor"] != selection["head"] else ""
                if text.strip():
                    copy(text, write)
                    count = f"{len(text)} character{'' if len(text) == 1 else 's'}"
                    note = (f"Copied {count} to the clipboard", time.monotonic() + NOTE_SECONDS)
                else:
                    selection = None
        elif button == 0:  # Pressed: in the box, a selection starts there.
            inside = not off and 1 <= x <= layout.cols
            selection = {"anchor": where, "head": where, "held": True} if inside else None
        elif selection is not None and selection["held"]:  # Dragged.
            selection["head"] = where
            scroll.move(-off)

    def draw(frame, state, with_box):
        """The header, and the box too if `with_box`, as the box only changes with output. The
        first draw has the box, and makes room for it by scrolling the terminal as needed."""
        nonlocal at, locate
        line1, line2 = header(progress, layout, frame, state)
        lines = [line1, line2]
        if with_box:
            title = args.title
            if scroll.shown:
                title += f" ─── ↑ {scroll.shown} lines, q: back to the end"
            body, first = scroll.view(rows, layout), scroll.first()
            for i, line in enumerate(body):
                if part := selected(first + i):
                    # Up to the end of what the line says, but for the selection's last line.
                    start, end = part
                    if first + i != max(selection["anchor"], selection["head"])[0]:
                        end = max(min(end, cells(SGR.sub("", line).rstrip())), start + 1)
                    body[i] = highlight(line, start, end)
            lines += box_lines(body, layout, title, note[0] if note else "")
        text = "\x1b[?2026h\x1b[?25l" + NOWRAP + to_top()
        # Each line cleared before it is drawn: after, with autowrap off, it would clear the last
        # column, the box's right border.
        text += "\r\n".join(f"\x1b[K{line}" for line in lines)
        if with_box:
            text += "\x1b[J"
        at = len(lines) - 1
        if state == "running" and not screen.cursor.hidden and not scroll.shown:
            y = layout.box_top + 1 + screen.cursor.y
            x = 2 + min(screen.cursor.x, layout.inner_cols - 1) + 1
            if y != at:
                text += f"\x1b[{abs(y - at)}{'B' if y > at else 'A'}"
            text += f"\x1b[{x}G\x1b[?25h"
            at = y
        if locate and with_box:
            # Where the cursor is now tells where the display is: the terminal may have scrolled
            # to make room for it.
            locate = False
            asked.append(at)
            text += "\x1b[6n"
        write(text + WRAP + "\x1b[?2026l")

    pending_g = False

    def keys(data):
        """Scroll by the keys that are for scrolling, and return the rest, for the command."""
        nonlocal pending_g, top_row
        sizes = {"line": 1, "half": max(1, layout.inner_lines // 2),
                 "page": max(1, layout.inner_lines - 1), "all": HISTORY}
        rest = []
        waits = None  # Whether the command waits for input: looked up once, when a key needs it.
        for key in KEY.findall(data):
            if key.startswith(b"\x1b[<"):  # The mouse.
                try:
                    button, x, y = (int(n) for n in key[3:-1].split(b";"))
                except ValueError:
                    continue
                mouse(button, x, y, key.endswith(b"M"))
                continue
            if asked and (m := CURSOR_AT.fullmatch(key)):  # Where the cursor is, as asked.
                top_row = int(m[1]) - asked.popleft()
                continue
            if key in ALWAYS:
                way, size = ALWAYS[key]
                scroll.move(way * sizes[size])
                continue
            if key == b"\x03":
                rest.append(key)
                continue
            if scroll.target:  # Scrolled back: every key is for scrolling.
                if key == b"g":
                    if pending_g:
                        scroll.move(HISTORY)
                    pending_g = not pending_g
                    continue
                pending_g = False
                if key in KEYS:
                    way, size = KEYS[key]
                    scroll.move(way * sizes[size])
                elif key in (b"q", b"\x1b"):
                    scroll.move(-HISTORY)
                continue
            # At the end, the command gets the keys only while it is asking for input. Otherwise
            # they scroll, or do nothing, rather than show up in its output.
            if waits is None:
                waits = prompting(master, pid)
            if waits:
                pending_g = False
                rest.append(key)
            elif key == b"g":
                if pending_g:
                    scroll.move(HISTORY)
                pending_g = not pending_g
            else:
                pending_g = False
                if key in KEYS:
                    way, size = KEYS[key]
                    scroll.move(way * sizes[size])
        return b"".join(rest)

    exit_code = 1
    try:
        tty.setraw(stdin)
        write("\r" + MOUSE_ON)
        frame, last_draw, last_tick = 0, 0.0, time.monotonic()
        wait_status = None
        box_changed = True
        inputs = [stdin, master]
        while wait_status is None:
            if resized:
                resized = False
                layout = Layout(*terminal_size())
                screen.resize(layout.inner_lines, layout.inner_cols)
                rows.clear()
                set_size(master, layout.inner_lines, layout.inner_cols)
                write(to_top() + "\x1b[J")
                at = 0
                box_changed = True
                # The display is elsewhere now, and the lines are of another width.
                top_row, locate, selection = None, True, None
            try:
                ready, _, _ = select.select(
                    inputs, [], [], 1 / (SCROLL_FPS if scroll.target != scroll.shown else FPS))
            except InterruptedError:
                continue
            if stdin in ready:
                data = os.read(stdin, 4096)
                if data:
                    try:
                        os.write(master, keys(data))
                    except OSError:  # The command just exited.
                        pass
                else:  # The terminal is gone.
                    inputs.remove(stdin)
            if master in ready:
                try:
                    data = os.read(master, 65536)
                except OSError:
                    data = b""
                if data:
                    stream.feed(data)
                    box_changed = True
            done_pid, done_status = os.waitpid(pid, os.WNOHANG)
            if done_pid:
                # Its last output, but not what a process it left running writes later.
                while select.select([master], [], [], 0.05)[0]:
                    try:
                        data = os.read(master, 65536)
                    except OSError:
                        break
                    if not data:
                        break
                    stream.feed(data)
                wait_status = done_status
            read_status()
            now = time.monotonic()
            if note and now >= note[1]:
                note = None
                box_changed = True
            progress.animate(now - last_tick)
            last_tick = now
            moving = scroll.target != scroll.shown
            if now - last_draw >= 1 / (SCROLL_FPS if moving else FPS):
                box_changed = scroll.animate(now - last_draw) or box_changed
                frame = int(now * 12)
                draw(frame, "running", box_changed)
                box_changed = False
                last_draw = now

        exit_code = os.waitstatus_to_exitcode(wait_status)
        read_status()
        if exit_code == 0:
            progress.finish("Done")
            state = "done"
        else:
            if exit_code < 0:  # Killed by a signal: report it as a shell would.
                why = "Stopped by Ctrl+C" if -exit_code == signal.SIGINT else "Killed"
                exit_code = 128 - exit_code
            else:
                why = f"Failed (exit status {exit_code})"
            progress.description = f"{why}: {progress.description}"
            state = "failed"
        progress.shown = progress.target
    finally:
        termios.tcsetattr(stdin, termios.TCSAFLUSH, saved)
        write("\x1b[?25h" + WRAP + MOUSE_OFF)
        for y in range(screen.used_lines()):
            log_row(screen.buffer[y], screen.columns)
        log.close()
        status.close()
        os.unlink(status_path)

    # Once done, clear the display and leave only how it went and where the output is. After a
    # failure that stopped it, leave the last view too, with the box down to its last line of
    # output, as that is where the error is.
    lines = []
    if state == "failed":
        used = screen.used_lines()
        line1, line2 = header(progress, layout, 0, state)
        lines = [line1, line2] + box_lines([rows.get(y) for y in range(used)], layout, args.title)
        lines[0] = NOWRAP + lines[0]
        lines[-1] += WRAP
    if state == "done" and not failures:
        lines.append(f"   {GREEN}✓{RESET} {BOLD}Finished successfully{RESET}")
    # What the script listed for the user at its end, in the box that is now gone. Each list under
    # a heading in its own colour, with an empty line above.
    lists = [
        (RED, "✗ Encountered errors:", failures),
        (YELLOW, "Notes:", notes),
        (BLUE, "Reboot to apply:", reboots),
    ]
    for colour, heading, items in lists:
        if items:
            if lines:
                lines.append("")
            lines.append(f"   {colour}{heading}{RESET}")
            lines += [f"     - {item}" for item in items]
    if any(items for _, _, items in lists):
        lines.append("")
    log_path = args.log.replace(os.path.expanduser("~"), "~", 1)
    lines.append(f"   {BORDER}Full output: {log_path}{RESET}")
    write(to_top() + "\x1b[J" + "\r\n".join(lines) + "\r\n")
    sys.exit(exit_code)


if __name__ == "__main__":
    main()
