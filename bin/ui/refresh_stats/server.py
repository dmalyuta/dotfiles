#!/usr/bin/env python3
"""Local web page of how regularly the screen is refreshed, started by bin/refresh_stats.

Serves the page in static/ on 127.0.0.1 and opens it in the browser. The page shows what
collector.py (the user unit refresh-monitor.service) recorded into ~/.cache/refresh_stats, see
there for the files: the running boot's last hour by the second, or a whole boot by the minute,
with the sleeps, hibernations, screen-off and logged-out stretches and provision runs marked.

The page asks for:
  /api/boots                           the boots recorded, newest first, with their totals
  /api/update?boot=ID&res=sec|min&since=T&gaps_since=T
                                       the boot's rows and listed gaps after Unix time T, as CSV
                                       text for the page to parse, with its events and totals.
                                       The page calls this over and over while it follows the
                                       running boot, so it only reads the end of the files then.
"""

import argparse
import json
import os
import sys
import threading
import time
import webbrowser
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
from urllib.parse import parse_qs, urlsplit

HERE = os.path.dirname(os.path.abspath(__file__))
STATIC = os.path.join(HERE, "static")
FILES = {
    "/": ("index.html", "text/html; charset=utf-8"),
    "/index.html": ("index.html", "text/html; charset=utf-8"),
    "/app.js": ("app.js", "text/javascript; charset=utf-8"),
    "/style.css": ("style.css", "text/css; charset=utf-8"),
    # The theme shared by the dotfiles' pages, bin/ui/theme.css.
    "/theme.css": ("../../theme.css", "text/css; charset=utf-8"),
}
DATA = os.path.join(os.path.expanduser("~"), ".cache", "refresh_stats")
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
    return {
        "id": boot,
        "current": boot == now_boot,
        "meta": meta,
        "totals": summary.get("totals", {}),
        "event_count": len(events(data, folder, booted - 60, time.time() if boot == now_boot else updated, boot == now_boot)),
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
    info.update({
        "now": now,
        "res": res,
        "rows": rows_after(os.path.join(folder, f"{res}.csv"), num("since")),
        "gaps": rows_after(os.path.join(folder, "gaps.csv"), num("gaps_since")) if os.path.exists(
            os.path.join(folder, "gaps.csv")) else "",
        "events": events(data, folder, (info["meta"].get("booted") or info["first"]) - 60, end, info["current"]),
    })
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
        else:
            self.send(404, b"Not found", "text/plain")

    def log_message(self, *args):
        pass


def main():
    p = argparse.ArgumentParser(
        prog="refresh_stats",
        description="Show how regularly the screen is refreshed in the browser.")
    p.add_argument("--port", type=int, default=0, help="port on 127.0.0.1 (default: any free one)")
    p.add_argument("--dir", default=DATA, help="the recordings (default: ~/.cache/refresh_stats)")
    p.add_argument("--no-browser", action="store_true", help="only print the address")
    p.add_argument("--dump", action="store_true", help="print the boots and their totals as JSON and exit")
    args = p.parse_args()

    if args.dump:
        json.dump(boots(args.dir), sys.stdout, indent=1)
        print()
        return
    Handler.data = args.dir
    try:
        server = ThreadingHTTPServer(("127.0.0.1", args.port), Handler)
    except OSError as e:
        sys.exit(f"refresh_stats: can't listen on port {args.port}: {e.strerror}")
    url = f"http://127.0.0.1:{server.server_port}/"
    print(f"Refresh stats at {url} (Ctrl+C to stop)", flush=True)
    if not args.no_browser:
        threading.Thread(target=webbrowser.open, args=(url,), daemon=True).start()
    try:
        server.serve_forever()
    except KeyboardInterrupt:
        print()


if __name__ == "__main__":
    main()
