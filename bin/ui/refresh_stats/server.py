#!/usr/bin/env python3
# gui: How regularly the screen is refreshed, over time, and when that is recorded
"""Local web page of how regularly the screen is refreshed, at http://refresh_stats.localhost:
gui refresh_stats opens it.

Serves the page in static/ (see ../serve.py for how and when). The page shows what
collector.py (the user unit refresh-monitor.service) recorded into ~/.cache/refresh_stats, see
there for the files: a boot's last 10 hours of frames by the second (not for a boot of over a
month ago), or a whole boot by the minute,
with the sleeps, hibernations, screen-off and logged-out stretches and provision runs marked, and
the mode that it was recorded in.

With a mode for its argument (`always`, `efficient` or `off`, see collector.py) this instead sets
the mode that the recording is made in on this machine from now on, and exits.

The page asks for:
  /api/boots                           the boots recorded, newest first, with their totals
  /api/update?boot=ID&res=sec|min&since=T&gaps_since=T
                                       the boot's rows and listed gaps after Unix time T, as CSV
                                       text for the page to parse, with its events, modes and
                                       totals.
                                       The page calls this over and over while it follows the
                                       running boot, so it only reads the end of the files then.
"""

import argparse
import json
import os
import re
import subprocess
import sys
import time
from http.server import BaseHTTPRequestHandler
from urllib.parse import parse_qs, urlsplit

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.dirname(HERE))  # for serve.py, which the tools share

import serve

STATIC = os.path.join(HERE, "static")
FILES = {
    "/": ("index.html", "text/html; charset=utf-8"),
    "/index.html": ("index.html", "text/html; charset=utf-8"),
    "/app.js": ("app.js", "text/javascript; charset=utf-8"),
    "/style.css": ("style.css", "text/css; charset=utf-8"),
    # What the dotfiles' pages share: the theme, bin/ui/theme.css, and bin/ui/ui.js.
    "/theme.css": ("../../theme.css", "text/css; charset=utf-8"),
    "/ui.js": ("../../ui.js", "text/javascript; charset=utf-8"),
}
# The icons that the pages share, bin/ui/icons: the page draws one with
# `<use href="icons/NAME.svg#i">`.
ICONS = os.path.join(os.path.dirname(HERE), "icons")
ICON = re.compile(r"/icons/[a-z0-9-]+\.svg")
DATA = os.path.join(os.path.expanduser("~"), ".cache", "refresh_stats")
# The mode to record in, as the collector reads it: see MODE_FILE there.
MODE_FILE = os.path.join(os.path.expanduser("~"), ".local", "state", "refresh_stats", "mode")
MODES = {
    "always": "The screen's refreshes are recorded all the time.",
    "efficient": "The screen's refreshes are recorded only while the machine is in use, "
    "not while it is idle with a still screen.",
    "off": "The screen's refreshes aren't recorded.",
}
TAIL_BYTES = 256 * 1024  # Enough of a file's end for the rows of the last quarter of an hour.


def read(path):
    try:
        with open(path) as f:
            return f.read()
    except OSError:
        return ""


def read_json(path):
    try:
        return json.loads(read(path))
    except ValueError:
        return {}


def current_boot():
    return read("/proc/sys/kernel/random/boot_id").strip()


def boot_dir(data, boot):
    # Boot IDs are the names of folders there, nothing else.
    if not boot or os.sep in boot or boot.startswith("."):
        return None
    path = os.path.join(data, "boots", boot)
    return path if os.path.isdir(path) else None


def rows_after(path, since):
    """The header and the rows of a CSV file whose first column is over `since`, as text."""
    try:
        with open(path, "rb") as f:
            header = f.readline()
            if since > 0:
                size = f.seek(0, os.SEEK_END)
                if size - TAIL_BYTES > len(header):
                    f.seek(size - TAIL_BYTES)
                    f.readline()  # The rest of a row cut in two.
                    if float(f.readline().split(b",", 1)[0] or 0) > since:
                        f.seek(len(header))  # The rows wanted start before this tail.
                else:
                    f.seek(len(header))
            body = f.read()
    except (OSError, ValueError):
        return ""
    if since > 0:
        lines = body.split(b"\n")
        # Rows are in time order: drop those up to `since` from the front.
        lo, hi = 0, len(lines)
        while lo < hi:
            mid = (lo + hi) // 2
            first = lines[mid].split(b",", 1)[0]
            try:
                old = float(first) <= since
            except ValueError:
                old = False
            if old:
                lo = mid + 1
            else:
                hi = mid
        body = b"\n".join(lines[lo:])
    return (header + body).decode("ascii", "replace")


def provision_runs(data):
    """provision's runs: [start, end, running], from the lines provision appends. A run without
    an end is running, or was cut short (by its own reboot, say): end is None either way."""
    started, runs = {}, []
    for line in read(os.path.join(data, "provision.csv")).splitlines():
        f = line.split(",")
        try:
            what, t, pid = f[0], float(f[1]), f[2]
        except (IndexError, ValueError):
            continue
        if what == "start":
            started[pid] = len(runs)
            runs.append([t, None, False])
        elif what == "end" and pid in started:
            runs[started.pop(pid)][1] = t
    for pid, i in started.items():
        runs[i][2] = os.path.exists(f"/proc/{pid}")
    return runs


def events(data, folder, start, end, current):
    """The events of the boot that ran from Unix time start to end (`current`: it still runs):
    [start, end, kind], end None for one still going on."""
    out = []
    for line in read(os.path.join(folder, "events.csv")).splitlines():
        f = line.split(",")
        try:
            out.append([float(f[0]), float(f[1]), f[2]])
        except (IndexError, ValueError):
            pass
    for a, b, running in provision_runs(data):
        if not start <= a <= end:
            continue
        # One cut short ran until the boot's recording ended, as far as can be told.
        if b is None and not (running and current):
            b = a if current else end
        out.append([a, b, "provision"])
    out.sort(key=lambda e: e[0])
    return out


def read_mode():
    mode = read(MODE_FILE).strip()
    return mode if mode in MODES else "always"


def write_mode(mode):
    os.makedirs(os.path.dirname(MODE_FILE), exist_ok=True)
    with open(MODE_FILE + ".new", "w") as f:
        f.write(mode + "\n")
    os.replace(MODE_FILE + ".new", MODE_FILE)


def set_mode(mode):
    """Have the recording made in `mode` from now on, and say so."""
    was = read_mode()
    write_mode(mode)
    print(f"Recording mode: {mode}" + ("" if was == mode else f" (was {was})") + f". {MODES[mode]}")
    # The collector follows the file by itself, if it runs.
    try:
        active = (
            subprocess.run(
                ["systemctl", "--user", "-q", "is-active", "refresh-monitor.service"], timeout=10
            ).returncode
            == 0
        )
    except (OSError, subprocess.SubprocessError):
        active = True
    if not active and mode != "off":
        print(
            "The recording isn't running, though: start it with "
            "systemctl --user start refresh-monitor (provision sets it up)."
        )


def modes(folder, first):
    """The modes that the boot in `folder` was recorded in: [since, mode] at each change. A boot
    from before modes were recorded was in `always`, since its first recording at `first`."""
    out = []
    for line in read(os.path.join(folder, "modes.csv")).splitlines():
        f = line.split(",")
        try:
            if f[1] in MODES:
                out.append([float(f[0]), f[1]])
        except (IndexError, ValueError):
            pass
    return out or ([[first, "always"]] if first else [])


OFF_EVENTS = {"sleep", "hibernate", "screen_off", "locked", "locked_off", "logged_out"}


def efficient_idle_refreshes(folder, evs, boot_modes, end, period_ms):
    """Estimate refreshes that occurred while the screen was on, awake, unlocked and idle in
    `efficient` mode (when the probe paused), so boot totals match the page's skip-rate
    denominator."""
    if not period_ms or not boot_modes:
        return 0
    eff = []
    for i, (since, mode) in enumerate(boot_modes):
        if mode != "efficient":
            continue
        b = boot_modes[i + 1][0] if i + 1 < len(boot_modes) else end
        if b > since:
            eff.append((since, b))
    if not eff:
        return 0
    # Subtract non-desktop events from efficient spans to get total awake/unlocked efficient time.
    off = sorted(
        (ea, end if eb is None else eb) for ea, eb, kind in evs if kind in OFF_EVENTS
    )
    merged_off = []
    for a, b in off:
        if merged_off and a <= merged_off[-1][1]:
            merged_off[-1] = (merged_off[-1][0], max(merged_off[-1][1], b))
        else:
            merged_off.append((a, b))
    awake_eff = []
    for ea, eb in eff:
        cur = ea
        for ha, hb in merged_off:
            if hb <= cur:
                continue
            if ha >= eb:
                break
            if ha > cur:
                awake_eff.append((cur, ha))
            cur = max(cur, hb)
        if cur < eb:
            awake_eff.append((cur, eb))
    awake_s = sum(b - a for a, b in awake_eff)
    # Subtract exact recorded `span` inside awake_eff (min.csv + sec.csv after last flushed minute).
    rec_s = 0.0
    last_min = 0.0
    try:
        with open(os.path.join(folder, "min.csv")) as f:
            hdr = f.readline().strip().split(",")
            ti, si = hdr.index("t"), hdr.index("span")
            for line in f:
                cols = line.split(",")
                if len(cols) > max(ti, si) and cols[ti] and cols[si]:
                    t, sp = float(cols[ti]), float(cols[si])
                    last_min = max(last_min, t + 60)
                    mid = t + 30.0
                    if any(a <= mid <= b for a, b in awake_eff):
                        rec_s += sp
    except (OSError, ValueError):
        pass
    try:
        with open(os.path.join(folder, "sec.csv")) as f:
            hdr = f.readline().strip().split(",")
            ti, si = hdr.index("t"), hdr.index("span")
            for line in f:
                cols = line.split(",")
                if len(cols) > max(ti, si) and cols[ti] and cols[si]:
                    t = float(cols[ti])
                    if t >= last_min and any(a <= t + 0.5 <= b for a, b in awake_eff):
                        rec_s += float(cols[si])
    except (OSError, ValueError):
        pass
    return round(max(0.0, awake_s - rec_s) / (period_ms / 1000.0))


def boot_info(data, boot, now_boot):
    folder = boot_dir(data, boot)
    meta = read_json(os.path.join(folder, "meta.json"))
    summary = read_json(os.path.join(folder, "summary.json"))
    try:
        with open(os.path.join(folder, "min.csv"), "rb") as f:
            f.readline()
            first = float(f.readline().split(b",", 1)[0] or 0)
    except (OSError, ValueError):
        first = 0
    updated = summary.get("updated") or os.path.getmtime(folder)
    booted = meta.get("booted") or first or updated
    end = time.time() if boot == now_boot else updated
    evs = events(data, folder, booted - 60, end, boot == now_boot)
    totals = dict(summary.get("totals", {}))
    est = efficient_idle_refreshes(
        folder, evs, modes(folder, first or booted), end, totals.get("period_ms") or 0
    )
    if est > 0 and totals.get("refreshes"):
        totals["est_refreshes"] = est
        totals["refreshes"] = totals["refreshes"] + est
    return {
        "id": boot,
        "current": boot == now_boot,
        "meta": meta,
        "totals": totals,
        "event_count": len(evs),
        "first": first or meta.get("booted") or updated,
        "last": updated,
    }


def boots(data):
    now_boot = current_boot()
    out = []
    try:
        names = os.listdir(os.path.join(data, "boots"))
    except OSError:
        names = []
    for name in names:
        if boot_dir(data, name):
            out.append(boot_info(data, name, now_boot))
    out.sort(key=lambda b: b["meta"].get("booted") or b["first"], reverse=True)
    return {"now": time.time(), "current": now_boot, "boots": out}


def update(data, q):
    boot = q.get("boot", [""])[0]
    folder = boot_dir(data, boot)
    if not folder:
        return None
    res = "min" if q.get("res", ["sec"])[0] == "min" else "sec"

    def num(name):
        try:
            return float(q.get(name, ["0"])[0])
        except ValueError:
            return 0.0

    info = boot_info(data, boot, current_boot())
    now = time.time()
    end = now if info["current"] else info["last"]
    info.update(
        {
            "now": now,
            "res": res,
            "rows": rows_after(os.path.join(folder, f"{res}.csv"), num("since")),
            "gaps": rows_after(os.path.join(folder, "gaps.csv"), num("gaps_since"))
            if os.path.exists(os.path.join(folder, "gaps.csv"))
            else "",
            "switches": rows_after(os.path.join(folder, "switches.csv"), num("switches_since"))
            if os.path.exists(os.path.join(folder, "switches.csv"))
            else "",
            "events": events(
                data,
                folder,
                (info["meta"].get("booted") or info["first"]) - 60,
                end,
                info["current"],
            ),
            "modes": modes(folder, info["first"]),
            # The mode set now on this machine: the last of `modes` once the collector follows.
            "mode": read_mode(),
        }
    )
    return info


class Handler(BaseHTTPRequestHandler):
    data = DATA

    def send(self, code, body, content_type):
        self.send_response(code)
        self.send_header("Content-Type", content_type)
        self.send_header("Content-Length", str(len(body)))
        self.send_header("Cache-Control", "no-store")
        self.end_headers()
        self.wfile.write(body)

    def do_GET(self):
        url = urlsplit(self.path)
        if url.path == "/api/boots":
            self.send(200, json.dumps(boots(self.data)).encode(), "application/json")
        elif url.path == "/api/update":
            out = update(self.data, parse_qs(url.query))
            if out is None:
                self.send(404, b"No such boot", "text/plain")
            else:
                self.send(200, json.dumps(out).encode(), "application/json")
        elif url.path in FILES:
            name, ctype = FILES[url.path]
            with open(os.path.join(STATIC, name), "rb") as f:
                self.send(200, f.read(), ctype)
        elif ICON.fullmatch(url.path):
            try:
                with open(os.path.join(ICONS, url.path.rsplit("/", 1)[1]), "rb") as f:
                    self.send(200, f.read(), "image/svg+xml")
            except OSError:
                self.send(404, b"Not found", "text/plain")
        else:
            self.send(404, b"Not found", "text/plain")

    def do_POST(self):
        url = urlsplit(self.path)
        if url.path == "/api/mode":
            try:
                n = int(self.headers.get("Content-Length", "0"))
                body = json.loads(self.rfile.read(n).decode() or "{}") if n > 0 else {}
                mode = body.get("mode", "")
            except (ValueError, UnicodeDecodeError):
                mode = ""
            if mode not in MODES:
                self.send(400, b"Invalid mode", "text/plain")
                return
            write_mode(mode)
            self.send(200, json.dumps({"mode": mode}).encode(), "application/json")
        else:
            self.send(404, b"Not found", "text/plain")

    def log_message(self, *args):
        pass


def main():
    p = argparse.ArgumentParser(
        prog="gui refresh_stats",
        formatter_class=argparse.RawDescriptionHelpFormatter,
        description="Show how regularly the screen is refreshed, as a page in the browser.\n"
        "With a mode, set when that is recorded in the background instead.",
        epilog="modes, for this machine, from now on until another is set (now: "
        + read_mode()
        + "):\n"
        "  always      Record all the time. A frame is drawn at every refresh for it, so the\n"
        "              graphics card never idles: that costs power on a still screen.\n"
        "  efficient   Record only while the machine is in use: there was input in the last\n"
        "              second, or an app keeps the screen awake (a video). Costs nothing\n"
        "              while it is idle with a still screen, which then isn't recorded.\n"
        "  off         Don't record. Sleeps and hibernations still are.\n\n"
        "More in `man gui-refresh_stats`.",
    )
    p.add_argument(
        "mode",
        nargs="?",
        choices=list(MODES),
        metavar="always|efficient|off",
        help="set when the recording is made, and exit (see below)",
    )
    p.add_argument(
        "--local",
        action="store_true",
        help="serve the page from this command until Ctrl+C, not at http://refresh_stats.localhost",
    )
    p.add_argument(
        "--port",
        type=int,
        default=0,
        help="with --local: port on 127.0.0.1 (default: any free one)",
    )
    p.add_argument(
        "--dir",
        default=DATA,
        help="the recordings (default: ~/.cache/refresh_stats; another implies --local)",
    )
    p.add_argument("--no-browser", action="store_true", help="only print the address")
    p.add_argument(
        "--dump", action="store_true", help="print the boots and their totals as JSON and exit"
    )
    args = p.parse_args()

    if args.mode:
        set_mode(args.mode)
        return
    if args.dump:
        json.dump(boots(args.dir), sys.stdout, indent=1)
        print()
        return
    Handler.data = args.dir
    local = args.local or args.port or args.dir != DATA
    if not local and serve.hosted():
        serve.open_page("refresh_stats", "Refresh stats", not args.no_browser)
        return
    serve.start("refresh_stats", Handler, args.port).run("Refresh stats", not args.no_browser)


if __name__ == "__main__":
    main()
