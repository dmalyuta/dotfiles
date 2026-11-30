#!/usr/bin/env python3
"""Records how regularly the screen is refreshed, for bin/refresh_stats to show.

Runs in the background for as long as the desktop session does, as the user unit
refresh-monitor.service (config/systemd-user). It runs the probe (scripts/refresh-probe), an
invisible overlay window that has the compositor draw a frame at every refresh and reports when
each one reached the screen, and times the mouse's motion from its input device. Out of that it
keeps, for the running boot, in ~/.cache/refresh_stats/boots/BOOT_ID:

  sec.csv       one row per second with frames, for the last 10 hours of them (older rows are
                dropped): 10 hours of the screen being on, however long ago they began
  min.csv       one row per minute, for the whole boot
  gaps.csv      each gap between frames that skipped a refresh (at most GAPS_PER_MINUTE a minute)
  events.csv    sleeps, hibernations, and stretches with the screen off or nobody logged in
  modes.csv     the mode this recorded in, see below: a row at each change, with its time
  meta.json     the machine, kernel and graphics driver of the boot
  summary.json  totals over the boot, for the list of boots

Earlier boots' folders stay as they are for KEEP_BOOT_DAYS after their last recording. After that
a boot is kept by the minute only: its sec.csv is deleted at the next start of this. The sleeps and hibernations are the kernel's own log of
them, read at each start and after a gap that spans one, so they are listed even where the probe
doesn't outlive a sleep. A logged-out stretch runs from the last recording (or the boot) to the
login of the desktop session that this was started in, as logind has it. The columns of sec.csv and min.csv are COLUMNS below.

How a frame is judged. The time between two frames, in refresh periods, should be 1. Two or more
is a gap that skipped refreshes: the screen showed the same picture again. A gap of over
PAUSE_SECONDS is not that but a pause: the screen was off or the machine slept, and no frames
were wanted. Each frame time should also sit on the refresh grid (its distance from the frame
before a whole number of periods), and be on CLOCK_MONOTONIC: it is the driver's vblank
timestamp, which NVIDIA's driver has given on another clock.

The mode says when this records: `always`, `efficient` or `off`. It is what `refresh_stats MODE`
last set on this machine, kept in MODE_FILE, and followed here within a second of a change.
Drawing a frame at every refresh costs power on a screen that would stand still. With
`efficient` the probe only does so while the machine is in use (see scripts/refresh-probe): the
stretches that it is idle for aren't recorded at all, as neither frames nor gaps, and nor is the
screen going off in them. With `off` there is no probe, and only sleeps and hibernations are
recorded.

The last HOLD_SECONDS before this is stopped aren't recorded: frames come unevenly while the
session is torn down at a logout, or the screens go away before a sleep, and that says nothing
about how the screen is refreshed in use. So each frame is counted HOLD_SECONDS after it came,
and the files are that far behind.

Usage: collector.py [--dir DIR] [--probe PATH]
"""

import argparse
import fcntl
import glob
import json
import os
import re
import select
import signal
import struct
import subprocess
import sys
import time
from collections import deque

HOME = os.path.expanduser("~")
DATA = os.path.join(HOME, ".cache", "refresh_stats")
PROBE = os.path.join(HOME, ".local", "lib", "refresh_stats", "probe")
# The mode to record in, one word. Not with the recordings: it is a setting of the machine, kept
# when those are cleared.
MODE_FILE = os.path.join(HOME, ".local", "state", "refresh_stats", "mode")
MODES = ("always", "efficient", "off")

PAUSE_SECONDS = 1.0     # A longer gap between frames is a pause, not skipped refreshes.
SCREEN_OFF_SECONDS = 5  # A pause this long, without a sleep, is listed as an event.
OFF_GRID_MS = 0.5       # A frame further from the refresh grid counts as off it.
WARM_UP_FRAMES = 40     # The probe's first frames aren't judged.
HOLD_SECONDS = 2.0      # Nor is what came this long before the recording was stopped.
KEEP_SECONDS = 36000    # sec.csv keeps this many rows: 10 hours of seconds with frames.
KEEP_BOOT_DAYS = 30     # An earlier boot keeps its sec.csv for this long after its last recording.
GAPS_PER_MINUTE = 60    # More gaps than this in a minute are counted, not listed.
ERR_BINS = 22           # Timing error histogram: under -1 ms, 20 bins of 0.1 ms, 1 ms and over.
GAP_BINS = 5            # Gap length histogram: 1, 2, 3, 4, and 5 or more refresh periods.
SMOOTH_BINS = 10        # Smoothness histogram: seconds by their smoothness, in tenths.
# Smoothness is 0 where a picture stays on screen this many times longer than it should, at a
# moment picked at random: as with one frame in three missing, all the time.
CHOPPY_RATIO = 1.5
# This many single skipped refreshes in a second don't lower its smoothness: nobody sees them.
FORGIVEN_SKIPS = 2

# Which clock the frame times are on, the `clock` column: the worst seen in the row.
CLOCK_MONOTONIC, CLOCK_RAW, CLOCK_UNKNOWN = 0, 1, 2

COLUMNS = (
    ["t",            # Unix time at the start of the row's second or minute
     "span",         # seconds between the frames counted here, pauses left out
     "frames",       # frames shown
     "refreshes",    # screen refreshes that passed between them
     "skipped",      # of those, the refreshes without a new frame
     "long_gaps",    # gaps between frames that skipped at least one
     "discarded",    # frames the compositor never showed
     "pauses",       # gaps over PAUSE_SECONDS, and the seconds in them
     "pause_s",
     "worst_ms",     # longest gap between frames, pauses left out
     "err_sum_ms",   # sum and largest of the frames' distances from the refresh grid
     "err_max_ms",
     "off_grid",     # frames over OFF_GRID_MS from the grid
     "lag_mono_ms",  # the least time a frame's time took to arrive, read on CLOCK_MONOTONIC
     "lag_raw_ms",   # and on CLOCK_MONOTONIC_RAW
     "clock",        # 0 frame times on CLOCK_MONOTONIC, 1 on CLOCK_MONOTONIC_RAW, 2 neither
     "mono_raw_s",   # CLOCK_MONOTONIC minus CLOCK_MONOTONIC_RAW
     "period_ms",    # the refresh period
     "m_refreshes",  # refreshes and skipped refreshes while the mouse was moving
     "m_skipped"]
    + [f"g{i + 1}" for i in range(GAP_BINS)]
    + [f"e{i}" for i in range(ERR_BINS)]
    # Added later, so after the others: files from before lack them, see Recorder.
    + ["smooth"]     # the smoothness of the row's second, or of the least smooth of its seconds
    + [f"s{i}" for i in range(SMOOTH_BINS)])
SUMS = ["span", "frames", "refreshes", "skipped", "long_gaps", "discarded", "pauses", "pause_s",
        "err_sum_ms", "off_grid", "m_refreshes", "m_skipped"]
MAXES = ["worst_ms", "err_max_ms", "clock"]
MINS = ["lag_mono_ms", "lag_raw_ms", "smooth"]
LAST = ["mono_raw_s", "period_ms"]


class Bucket:
    """The figures of one row: a second, a minute, or the whole boot."""

    def __init__(self, t=0.0):
        self.v = {c: 0 for c in COLUMNS}
        self.v["t"] = t
        self.v["lag_mono_ms"] = self.v["lag_raw_ms"] = self.v["smooth"] = None
        self.gaps = [0] * GAP_BINS
        self.errs = [0] * ERR_BINS
        self.smooths = [0] * SMOOTH_BINS
        self.gap_sq = 0.0  # The sum of the squares of a second's gaps, for its smoothness.

    def add(self, other):
        for c in SUMS:
            self.v[c] += other.v[c]
        for c in MAXES:
            self.v[c] = max(self.v[c], other.v[c])
        for c in MINS:
            if other.v[c] is not None:
                self.v[c] = other.v[c] if self.v[c] is None else min(self.v[c], other.v[c])
        for c in LAST:
            if other.v[c]:
                self.v[c] = other.v[c]
        self.gaps = [a + b for a, b in zip(self.gaps, other.gaps)]
        self.errs = [a + b for a, b in zip(self.errs, other.errs)]
        self.smooths = [a + b for a, b in zip(self.smooths, other.smooths)]

    def rate_smoothness(self):
        """Rate this second, once it is over: how smooth the screen was in it, 1 to 0.

        At a moment picked at random, the picture on screen stays there for sum(gap^2) / sum(gap)
        from one frame to the next: long gaps count for more, as more moments fall into them.
        With a frame at every refresh that is the refresh period, and the smoothness is 1. It is
        0 from CHOPPY_RATIO times the period on: one frame in three missing all second, or a
        single gap of some 80 ms on a 75 Hz screen. Up to FORGIVEN_SKIPS gaps of two periods (one
        skipped refresh each) count as if their frame had come, so a second with only those is 1.
        """
        span, period = self.v["span"], self.v["period_ms"] / 1000
        if span <= 0 or period <= 0:
            return
        # A gap of two periods is 4 period^2 of the sum, the two gaps it should have been are 2.
        forgiven = min(FORGIVEN_SKIPS, self.gaps[1]) * 2 * period ** 2
        ratio = (self.gap_sq - forgiven) / span / period
        smooth = max(0.0, min(1.0, 1 - (ratio - 1) / (CHOPPY_RATIO - 1)))
        self.v["smooth"] = smooth
        self.smooths[min(SMOOTH_BINS - 1, int(smooth * SMOOTH_BINS))] += 1

    def empty(self):
        return not (self.v["frames"] or self.v["discarded"] or self.v["pauses"])

    def line(self):
        out = []
        for c in COLUMNS[:COLUMNS.index("g1")]:
            x = self.v[c]
            if x is None:
                out.append("")
            elif isinstance(x, float):
                out.append(f"{x:.3f}".rstrip("0").rstrip("."))
            else:
                out.append(str(x))
        smooth = self.v["smooth"]
        return ",".join(out + [str(n) for n in self.gaps + self.errs]
                        + ["" if smooth is None else f"{smooth:.3f}".rstrip("0").rstrip(".")]
                        + [str(n) for n in self.smooths]) + "\n"

    def totals(self):
        return dict(self.v, gaps=self.gaps, errs=self.errs, smooths=self.smooths)

    @classmethod
    def from_totals(cls, d):
        b = cls(d.get("t", 0.0))
        for c in COLUMNS[:COLUMNS.index("g1")]:
            if c in d:
                b.v[c] = d[c]
        b.gaps = (list(d.get("gaps", [])) + [0] * GAP_BINS)[:GAP_BINS]
        b.errs = (list(d.get("errs", [])) + [0] * ERR_BINS)[:ERR_BINS]
        b.v["smooth"] = d.get("smooth")
        b.smooths = (list(d.get("smooths", [])) + [0] * SMOOTH_BINS)[:SMOOTH_BINS]
        return b


def read(path):
    try:
        with open(path) as f:
            return f.read().strip()
    except OSError:
        return ""


def run(*cmd):
    try:
        return subprocess.run(cmd, capture_output=True, text=True, timeout=20).stdout
    except (OSError, subprocess.SubprocessError):
        return ""


def read_mode():
    """The mode to record in: `always` unless MODE_FILE names another."""
    mode = read(MODE_FILE)
    return mode if mode in MODES else "always"


def display_drivers():
    """The kernel driver of each graphics card with a screen on it, e.g. ["nvidia"]."""
    drivers = []
    for status in sorted(glob.glob("/sys/class/drm/card*-*/status")):
        if read(status) != "connected" or read(os.path.join(os.path.dirname(status), "enabled")) != "enabled":
            continue
        # /sys/class/drm/card1-HDMI-A-2 is a connector of /sys/class/drm/card1.
        card = re.sub(r"-[^/]*$", "", os.path.dirname(status))
        try:
            driver = os.path.basename(os.readlink(os.path.join(card, "device", "driver")))
        except OSError:
            continue
        if driver not in drivers:
            drivers.append(driver)
    return drivers


def boot_meta(boot_id):
    uname = os.uname()
    meta = {
        "boot_id": boot_id,
        "host": uname.nodename,
        "kernel": uname.release,
        # When the machine booted: now, less the time since then, sleeps included.
        "booted": time.time() - time.clock_gettime(time.CLOCK_BOOTTIME),
        "display_drivers": display_drivers(),
        "cmdline": [a for a in read("/proc/cmdline").split() if a.startswith(("nvidia", "amdgpu", "i915", "xe."))],
    }
    nvidia = read("/sys/module/nvidia/version")
    if nvidia:
        meta["nvidia"] = nvidia
        meta["nvidia_patches"] = run("modinfo", "-F", "patched_with", "nvidia").strip()
    return meta


def open_mice():
    """The pointing devices, with their event times set to CLOCK_MONOTONIC."""
    eviocsclockid = 0x400445A0
    mice, seen = [], set()
    for path in glob.glob("/dev/input/by-id/*-event-mouse") + glob.glob("/dev/input/by-path/*-event-mouse"):
        real = os.path.realpath(path)
        if real in seen:
            continue
        seen.add(real)
        try:
            fd = os.open(real, os.O_RDONLY | os.O_NONBLOCK)
            fcntl.ioctl(fd, eviocsclockid, struct.pack("i", time.CLOCK_MONOTONIC))
            mice.append(fd)
        except OSError:
            pass
    return mice


def sleeps_since(since):
    """The sleeps and hibernations the kernel logged since Unix time `since`: (start, end, kind)."""
    out = run("journalctl", "-k", "-b", "-o", "short-unix", "--no-pager", f"--since=@{int(since)}",
              "-g", "PM: (suspend|hibernation: hibernation) (entry|exit)")
    events, start, kind = [], None, None
    for line in out.splitlines():
        m = re.match(r"\s*(\d+\.\d+) .*PM: (suspend|hibernation: hibernation) (entry|exit)", line)
        if not m:
            continue
        t = float(m[1])
        if m[3] == "entry":
            start, kind = t, "hibernate" if m[2].startswith("hibernation") else "sleep"
        elif start is not None:
            events.append((start, t, kind))
            start = None
    return events


def session_started():
    """When the user's desktop session was logged in to, as Unix time, from logind. None if it
    can't be told."""
    login1 = ("busctl", "get-property", "org.freedesktop.login1")
    display = run(*login1, "/org/freedesktop/login1/user/self", "org.freedesktop.login1.User", "Display")
    m = re.search(r'"(/org/freedesktop/login1/session/[^"]+)"', display)
    if not m:
        return None
    m = re.match(r"t (\d+)", run(*login1, m[1], "org.freedesktop.login1.Session", "Timestamp"))
    return int(m[1]) / 1e6 if m and int(m[1]) else None


class Recorder:
    def __init__(self, folder):
        self.folder = folder
        os.makedirs(folder, exist_ok=True)
        self.sec_path = os.path.join(folder, "sec.csv")
        self.min_path = os.path.join(folder, "min.csv")
        self.header = ",".join(COLUMNS) + "\n"
        for path in (self.sec_path, self.min_path):
            if os.path.exists(path):
                with open(path) as f:
                    header = f.readline()
                    rows = f.readlines() if header != self.header else []
                if header != self.header and header.strip() and self.header.startswith(header.strip() + ","):
                    # A file from before columns were added at the end: its rows get them, empty.
                    more = "," * (self.header.count(",") - header.count(","))
                    with open(path + ".new", "w") as f:
                        f.write(self.header)
                        f.writelines(row.rstrip("\n") + more + "\n" for row in rows if row.strip())
                    os.replace(path + ".new", path)
                elif header != self.header:
                    # A file of other columns is set aside rather than mixed with these.
                    os.replace(path, path + ".old")
            if not os.path.exists(path):
                with open(path, "w") as f:
                    f.write(self.header)
        with open(self.sec_path) as f:
            self.sec_rows = max(0, sum(1 for _ in f) - 1)
        try:
            with open(os.path.join(folder, "summary.json")) as f:
                self.total = Bucket.from_totals(json.load(f).get("totals", {}))
        except (OSError, ValueError):
            self.total = Bucket()
        self.minute = None
        self.gaps_listed = (None, 0)
        self.events = 0
        try:
            with open(os.path.join(folder, "events.csv")) as f:
                self.events = sum(1 for _ in f)
        except OSError:
            pass
        self.first = None

    def second(self, bucket):
        """Record a finished second."""
        if bucket.empty():
            return
        with open(self.sec_path, "a") as f:
            f.write(bucket.line())
        self.sec_rows += 1
        if self.sec_rows > KEEP_SECONDS + KEEP_SECONDS // 5:
            self.trim()
        self.total.add(bucket)
        minute = bucket.v["t"] // 60 * 60
        if self.minute is not None and self.minute.v["t"] != minute:
            self.flush_minute()
        if self.minute is None:
            self.minute = Bucket(minute)
        self.minute.add(bucket)

    def trim(self):
        with open(self.sec_path) as f:
            rows = f.readlines()[1:][-KEEP_SECONDS:]
        with open(self.sec_path + ".new", "w") as f:
            f.write(self.header)
            f.writelines(rows)
        os.replace(self.sec_path + ".new", self.sec_path)
        self.sec_rows = len(rows)

    def flush_minute(self):
        if self.minute is not None and not self.minute.empty():
            with open(self.min_path, "a") as f:
                f.write(self.minute.line())
        self.minute = None
        self.summary()

    def summary(self):
        path = os.path.join(self.folder, "summary.json")
        with open(path + ".new", "w") as f:
            json.dump({"updated": time.time(), "events": self.events, "totals": self.total.totals()}, f)
        os.replace(path + ".new", path)

    def gap(self, t, gap_ms, skipped, moving, kind):
        minute = t // 60
        if self.gaps_listed[0] != minute:
            self.gaps_listed = (minute, 0)
        if self.gaps_listed[1] >= GAPS_PER_MINUTE:
            return
        self.gaps_listed = (minute, self.gaps_listed[1] + 1)
        path = os.path.join(self.folder, "gaps.csv")
        new = not os.path.exists(path)
        with open(path, "a") as f:
            if new:
                f.write("t,gap_ms,skipped,moving,kind\n")
            f.write(f"{t:.3f},{gap_ms:.1f},{skipped},{int(moving)},{kind}\n")

    def event(self, start, end, kind):
        with open(os.path.join(self.folder, "events.csv"), "a") as f:
            f.write(f"{start:.3f},{end:.3f},{kind}\n")
        self.events += 1

    def mode(self, t, mode, since=None):
        """Record that this records in `mode` from Unix time t, unless it did already. A boot
        recorded since `since`, from before modes were, was recorded in `always` until now."""
        path = os.path.join(self.folder, "modes.csv")
        rows = read(path).splitlines()
        if rows and rows[-1].split(",")[-1] == mode:
            return
        with open(path, "a") as f:
            if not rows and since is not None:
                f.write(f"{since:.3f},always\n")
                if mode == "always":
                    return
            f.write(f"{t:.3f},{mode}\n")

    def has(self, start, end, kinds):
        """Whether an event of one of `kinds` is recorded that overlaps Unix times start to end."""
        try:
            with open(os.path.join(self.folder, "events.csv")) as f:
                for line in f:
                    a, b, kind = line.strip().split(",")
                    if kind in kinds and float(a) < end and float(b) > start:
                        return True
        except (OSError, ValueError):
            pass
        return False

    def slept(self, start, end):
        """Whether a sleep or hibernation is recorded that overlaps Unix times start to end."""
        return self.has(start, end, ("sleep", "hibernate"))

    def logged_out(self, since, login):
        """Record that nobody was logged in from Unix time `since` (the boot, or the last
        recording before this start) to `login`, when the session was logged in to. Not if the
        session is older: this was only started again within it."""
        if login <= since or self.has(since, login, ("logged_out",)):
            return False
        self.event(since, login, "logged_out")
        self.summary()
        return True

    def sleeps(self, since=0):
        """Record the sleeps and hibernations that the kernel logged since Unix time `since` and
        that aren't recorded yet. Returns how many it added."""
        added = 0
        for start, end, kind in sleeps_since(since):
            if not self.slept(start, end):
                self.event(start, end, kind)
                added += 1
        if added:
            self.summary()
        return added


def thin_old_boots(data, running):
    """Delete the rows by the second of each boot, other than the `running` one, that was last
    recorded over KEEP_BOOT_DAYS ago. Its rows by the minute and all else of it stay."""
    for folder in glob.glob(os.path.join(data, "boots", "*")):
        if os.path.basename(folder) == running:
            continue
        try:
            with open(os.path.join(folder, "summary.json")) as f:
                last = float(json.load(f).get("updated") or 0)
        except (OSError, ValueError, TypeError, AttributeError):
            last = 0
        try:
            # Without that, when its rows by the minute were last added to.
            last = last or os.path.getmtime(os.path.join(folder, "min.csv"))
        except OSError:
            continue  # Not a boot's recording.
        if time.time() - last < KEEP_BOOT_DAYS * 86400:
            continue
        for name in ("sec.csv", "sec.csv.old", "sec.csv.new"):
            try:
                os.remove(os.path.join(folder, name))
            except OSError:
                pass


def main():
    p = argparse.ArgumentParser(description="Record how regularly the screen is refreshed.")
    p.add_argument("--dir", default=DATA, help="where to keep the recordings")
    p.add_argument("--probe", default=PROBE, help="the probe program")
    args = p.parse_args()

    boot_id = read("/proc/sys/kernel/random/boot_id")
    folder = os.path.join(args.dir, "boots", boot_id)
    # When the recording stopped the last time, if this boot has one.
    try:
        with open(os.path.join(folder, "summary.json")) as f:
            recorded_until = json.load(f).get("updated")
    except (OSError, ValueError):
        recorded_until = None
    # And when it began: the first minute recorded.
    try:
        with open(os.path.join(folder, "min.csv")) as f:
            f.readline()
            recorded_from = float(f.readline().split(",", 1)[0])
    except (OSError, ValueError):
        recorded_from = None
    rec = Recorder(folder)
    thin_old_boots(args.dir, boot_id)
    meta_path = os.path.join(folder, "meta.json")
    meta = boot_meta(boot_id)
    try:
        with open(meta_path) as f:
            meta["booted"] = json.load(f).get("booted", meta["booted"])
    except (OSError, ValueError):
        pass
    with open(meta_path, "w") as f:
        json.dump(meta, f)

    if not os.access(args.probe, os.X_OK):
        sys.exit(f"refresh_stats collector: can't run the probe {args.probe}. "
                 "Build it with scripts/refresh-probe/build in the dotfiles.")
    mode = None      # The mode recorded in, and its probe: none with `off`.
    probe = probe_fd = None
    mice = open_mice()
    mouse_event = struct.Struct("llHHi")
    moves = deque()  # Times the mouse moved, on CLOCK_MONOTONIC.

    stop = []
    signal.signal(signal.SIGTERM, lambda *a: stop.append(1))
    signal.signal(signal.SIGINT, lambda *a: stop.append(1))

    # The sleeps of this boot so far. Where the compositor closes the probe's window as the machine
    # goes to sleep (with NVIDIA's driver it loses its screens then), this ends, and systemd starts
    # it again after the wakeup: no gap between two frames spans the sleep, so it's taken from the
    # kernel's log here. Once more a bit later, for a wakeup whose end wasn't logged yet.
    rec.sleeps()
    sleeps_check = time.monotonic() + 20
    # Nobody was logged in before this session: since the session before it was logged out of,
    # which ended the recording, or since the boot, if the boot's recording began in this one.
    login = session_started()
    if login is not None and recorded_until is not None and login > recorded_until:
        rec.logged_out(recorded_until, login)
    elif login is not None and (recorded_from is None or login <= recorded_from):
        rec.logged_out(meta["booted"], login)
    # When this started waiting for the next frame, as Unix time, while none has come since the
    # start: a long wait for the first one is the screen being off, as after a wakeup that
    # nothing lit it for.
    waiting = None

    def wall_offset():
        # Unix time less CLOCK_MONOTONIC: constant, but for a sleep (which the clock leaves out)
        # or the clock being set.
        return time.time() - time.monotonic()

    def moved(a, b):
        return any(a <= t <= b for t in moves)

    buf = b""
    last = None        # The frame before: its time, its time on CLOCK_MONOTONIC, the offset then.
    # Gaps waiting to be counted, for HOLD_SECONDS: those still here at the end are dropped.
    pending = deque()
    bucket = None      # The second being filled, and which one it is on CLOCK_MONOTONIC.
    bucket_second = None
    discards = deque()  # When each frame was discarded, on CLOCK_MONOTONIC, held like the gaps.
    period = 0.0
    recent = deque(maxlen=200)  # The latest gaps, for the refresh period where none is stated.
    warm_up = [WARM_UP_FRAMES]

    def close_bucket():
        nonlocal bucket, bucket_second
        if bucket is not None:
            bucket.rate_smoothness()
            rec.second(bucket)
        bucket = bucket_second = None

    def into_bucket(second):
        nonlocal bucket, bucket_second
        if bucket_second != second:
            close_bucket()
            bucket, bucket_second = Bucket(float(int(second + wall_offset()))), second
        return bucket

    def settle(g):
        """Count the gap `g` between two frames, now that the mouse's motion around it is known."""
        b = into_bucket(int(g["end"]))
        v = b.v
        # The frames discarded up to this one.
        while discards and discards[0] <= g["end"]:
            discards.popleft()
            v["discarded"] += 1
        v["frames"] += 1
        for c, lag in (("lag_mono_ms", g["lag_mono"]), ("lag_raw_ms", g["lag_raw"])):
            v[c] = lag if v[c] is None else min(v[c], lag)
        v["clock"] = max(v["clock"], g["clock"])
        v["mono_raw_s"] = g["mono_raw"]
        v["period_ms"] = g["period"] * 1000
        if g["pause"]:
            v["pauses"] += 1
            v["pause_s"] += g["gap"]
            if g["gap"] < SCREEN_OFF_SECONDS and not g["slept"]:
                rec.gap(g["end"] + g["offset"], g["gap"] * 1000, 0, False, "pause")
            return
        n = g["n"]
        if n < 1:
            return  # Two frames with one vblank's time: no refresh passed between them.
        v["span"] += g["gap"]
        b.gap_sq += g["gap"] ** 2
        v["refreshes"] += n
        v["skipped"] += n - 1
        v["long_gaps"] += n > 1
        v["worst_ms"] = max(v["worst_ms"], g["gap"] * 1000)
        err = (g["gap"] - n * g["period"]) * 1000
        v["err_sum_ms"] += abs(err)
        v["err_max_ms"] = max(v["err_max_ms"], abs(err))
        v["off_grid"] += abs(err) > OFF_GRID_MS
        b.gaps[min(n, GAP_BINS) - 1] += 1
        b.errs[max(0, min(ERR_BINS - 1, int((err + 1.0) * 10) + 1 if err >= -1.0 else 0))] += 1
        moving = moved(g["start"] - 0.05, g["start"]) and moved(g["end"], g["end"] + 0.05)
        if moving:
            v["m_refreshes"] += n
            v["m_skipped"] += n - 1
        if n > 1:
            rec.gap(g["end"] + g["offset"], g["gap"] * 1000, n - 1, moving, "skip")

    def frame(t, mono, raw, refresh_ns):
        nonlocal last, period, waiting
        offset = wall_offset()
        if waiting is not None:
            if time.time() - waiting >= SCREEN_OFF_SECONDS and not rec.slept(waiting, time.time()):
                rec.event(waiting, time.time(), "screen_off")
            waiting = None
        if refresh_ns:
            period = refresh_ns / 1e9
        # The clock that the frame's time is on: it reaches the probe within a few refresh
        # periods of the vblank it is the time of.
        on_time = lambda lag: -0.002 <= lag <= 4 * (period or 0.02) + 0.005
        if on_time(mono - t):
            clock, shift = CLOCK_MONOTONIC, 0.0
        elif on_time(raw - t):
            clock, shift = CLOCK_RAW, mono - raw
        else:
            clock, shift = CLOCK_UNKNOWN, mono - t
        # The probe's first frames come unevenly, while the compositor takes its window in.
        if warm_up[0] > 0:
            warm_up[0] -= 1
            last = None
        if last is not None:
            gap = t - last[0]
            if not refresh_ns and 0 < gap < PAUSE_SECONDS:
                recent.append(gap)
                period = sorted(recent)[len(recent) // 2]
            # A sleep between the two frames, whatever is left of it on the frames' clock.
            slept = offset - last[2] > 2
            pause = slept or gap > PAUSE_SECONDS
            pending.append({
                "start": last[1], "end": t + shift, "gap": gap, "pause": pause, "slept": slept,
                "n": round(gap / period) if period else 1, "period": period, "offset": offset,
                "lag_mono": (mono - t) * 1000, "lag_raw": (raw - t) * 1000, "clock": clock,
                "mono_raw": mono - raw,
            })
            if slept:
                rec.sleeps(last[1] + last[2] - 30)
                # One that the kernel's log doesn't have: the gap itself.
                if not rec.slept(last[1] + last[2], t + shift + offset):
                    rec.event(last[1] + last[2], t + shift + offset, "sleep")
            elif gap >= SCREEN_OFF_SECONDS:
                rec.event(last[1] + offset, t + shift + offset, "screen_off")
        last = (t, t + shift, offset)

    def set_mode(new):
        """Record in the mode `new` from now on: with its probe, or none."""
        nonlocal mode, probe, probe_fd, buf, last, waiting
        if probe is not None:
            probe.terminate()
            probe.stdout.close()
            probe.wait()
        probe = probe_fd = None
        # The frames of the next probe don't follow on those of this one.
        buf, last, waiting = b"", None, None
        warm_up[0] = WARM_UP_FRAMES
        rec.mode(time.time(), new, recorded_from if mode is None else None)
        mode = new
        if mode == "off":
            return
        try:
            probe = subprocess.Popen([args.probe] + (["efficient"] if mode == "efficient" else []),
                                     stdout=subprocess.PIPE, bufsize=0)
        except OSError as e:
            sys.exit(f"refresh_stats collector: can't run the probe {args.probe}: {e.strerror}.")
        probe_fd = probe.stdout.fileno()
        os.set_blocking(probe_fd, False)
        waiting = time.time()

    last_summary = time.monotonic()
    while not stop:
        if read_mode() != mode:
            set_mode(read_mode())
        try:
            # With `off` there is nothing to read: the mouse's motion is left where it is.
            ready, _, _ = select.select([probe_fd] + mice if probe else [], [], [], 0.25 if probe else 1)
        except InterruptedError:
            continue
        now = time.monotonic()
        for fd in ready:
            if fd == probe_fd:
                try:
                    data = os.read(probe_fd, 65536)
                except BlockingIOError:
                    continue
                if not data:
                    stop.append("probe")
                    break
                buf += data
                *lines, buf = buf.split(b"\n")
                for line in lines:
                    f = line.split()
                    if len(f) == 5 and f[0] == b"F":
                        frame(float(f[1]), float(f[2]), float(f[3]), int(f[4]))
                    elif len(f) == 2 and f[0] == b"D":
                        discards.append(float(f[1]))
                    elif len(f) == 2 and f[0] == b"I":
                        # The machine is idle (the `efficient` mode): the frames stop here, and
                        # the next one doesn't follow on the last.
                        last = None
            else:
                try:
                    data = os.read(fd, mouse_event.size * 256)
                except OSError:
                    continue
                for i in range(0, len(data) - mouse_event.size + 1, mouse_event.size):
                    sec, usec, kind, code, _ = mouse_event.unpack_from(data, i)
                    # Relative motion, or a touchpad's finger position.
                    if (kind == 2 and code in (0, 1)) or (kind == 3 and code in (0, 1, 53, 54)):
                        t = sec + usec / 1e6
                        if not moves or t - moves[-1] > 0.002:
                            moves.append(t)
        while moves and moves[0] < now - 5 - HOLD_SECONDS:
            moves.popleft()
        # A gap is counted once it is clear that the recording went on for HOLD_SECONDS after
        # it (by when the mouse has long had its 50 ms after it).
        while pending and pending[0]["end"] + HOLD_SECONDS < now:
            settle(pending.popleft())
        if bucket_second is not None and now > bucket_second + 1.5 + HOLD_SECONDS:
            close_bucket()
        if now - last_summary > 60:
            last_summary = now
            rec.summary()
        if sleeps_check is not None and now > sleeps_check:
            sleeps_check = None
            rec.sleeps()

    # The probe ended after a while without frames: the screen was off until then (as when the
    # machine goes to sleep with its screen already off, see above).
    if "probe" in stop and last is not None and time.monotonic() - last[1] >= SCREEN_OFF_SECONDS:
        # On the clock offset of that last frame, so that a sleep since then isn't counted in.
        rec.event(last[1] + last[2], time.monotonic() + last[2], "screen_off")
    # What came in the last HOLD_SECONDS is left out, see the top: only the gaps before count.
    now = time.monotonic()
    while pending and pending[0]["end"] + HOLD_SECONDS < now:
        settle(pending.popleft())
    pending.clear()
    close_bucket()
    rec.flush_minute()
    if probe is not None:
        probe.terminate()
    # Without the probe (the compositor went away), have systemd start this again.
    sys.exit(1 if "probe" in stop else 0)


if __name__ == "__main__":
    main()
