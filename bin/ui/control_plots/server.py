#!/usr/bin/env python3
# gui: Bode plot, Nyquist plot, Nichols chart and root locus of the transfer functions that Julia sends
"""Local web page of the Bode plot, the Nyquist plot and the Nichols chart of transfer
functions, at http://control_plots.localhost: gui control_plots opens it.

The transfer functions come from Julia: control_plots(G) of the package ControlPlots
(config/julia/ControlPlots in the dotfiles, which says what it takes) writes those of the
Julia process that calls it to ~/.local/state/control_plots/plots.json, in the place of the
ones before. Nothing of this runs for that: the page asks for the file, at /api/plots, while
it shows, and draws what it finds. The file says what each transfer function is (its zeros,
poles, gain and delay), not points of its curves: the page works those out for the part of
the plot that shows, so a curve is as fine as the screen however far it is zoomed in.

Serves the page in static/ (see ../serve.py for how and when). The plots are drawn with
BokehJS, which is in static/vendor/ (nothing is fetched from the network).
"""

import argparse
import json
import os
import re
import sys
from http.server import BaseHTTPRequestHandler

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.dirname(HERE))  # for serve.py, which the tools share

import serve

STATIC = os.path.join(HERE, "static")
BOKEH = "3.9.1"
KATEX = "0.16.47"
FILES = {
    "/": ("index.html", "text/html; charset=utf-8"),
    "/index.html": ("index.html", "text/html; charset=utf-8"),
    "/app.js": ("app.js", "text/javascript; charset=utf-8"),
    # (The numbers, apart from the page: loaded by it and by its Web Worker, worker.js.)
    "/numerics.js": ("numerics.js", "text/javascript; charset=utf-8"),
    "/worker.js": ("worker.js", "text/javascript; charset=utf-8"),
    "/style.css": ("style.css", "text/css; charset=utf-8"),
    # What the dotfiles' pages share: the theme, bin/ui/theme.css, and bin/ui/ui.js.
    "/theme.css": ("../../theme.css", "text/css; charset=utf-8"),
    "/ui.js": ("../../ui.js", "text/javascript; charset=utf-8"),
}
ICONS = os.path.join(os.path.dirname(os.path.dirname(os.path.abspath(__file__))), "icons")
ICON = re.compile(r"/icons/[a-z0-9-]+\.svg")
# BokehJS: its version is in the name, so the browser keeps these for good.
LAYOUTS_MOST = 256 * 1024  # bytes of the saved layouts, at most
VENDOR = {
    f"/vendor/{name}-{BOKEH}.min.js": (
        f"vendor/{name}-{BOKEH}.min.js",
        "text/javascript; charset=utf-8",
    )
    for name in ("bokeh", "bokeh-api")
}
# KaTeX, which typesets the TeX of the tips (its version in the directory's name, as above).
KATEX_FILE = re.compile(
    rf"/vendor/katex-{re.escape(KATEX)}/"
    r"(katex\.min\.js|katex\.min\.css|fonts/KaTeX_[A-Za-z0-9_-]+\.woff2)"
)
KATEX_TYPES = {
    ".js": "text/javascript; charset=utf-8",
    ".css": "text/css; charset=utf-8",
    ".woff2": "font/woff2",
}
STATE = os.path.join(
    os.environ.get("XDG_STATE_HOME") or os.path.expanduser("~/.local/state"), "control_plots"
)
EMPTY = b'{"format": 1, "run": "", "source": null, "systems": []}'


def plots(folder):
    """What Julia wrote last, as it is, and a tag that changes when it does. Nothing yet (or
    a file that can't be read): no transfer functions."""
    path = os.path.join(folder, "plots.json")
    try:
        with open(path, "rb") as f:
            at = os.fstat(f.fileno())
            body = f.read()
    except OSError:
        return EMPTY, '"none"'
    return body, f'"{at.st_mtime_ns:x}-{at.st_size:x}"'


class Handler(BaseHTTPRequestHandler):
    state = STATE

    def send(self, code, body, content_type, headers=()):
        self.send_response(code)
        if code != 304:
            self.send_header("Content-Type", content_type)
            self.send_header("Content-Length", str(len(body)))
        for name, value in headers or [("Cache-Control", "no-store")]:
            self.send_header(name, value)
        self.end_headers()
        if code != 304 and self.command != "HEAD":
            self.wfile.write(body)

    def do_GET(self):
        path = self.path.split("?", 1)[0]
        if path == "/api/plots":
            # (The page asks this about once a second while it shows: answered with nothing
            # but the tag until the file is another.)
            body, tag = plots(self.state)
            headers = [("Cache-Control", "no-cache"), ("ETag", tag)]
            if self.headers.get("If-None-Match") == tag:
                self.send(304, b"", "", headers)
            else:
                self.send(200, body, "application/json", headers)
        elif path == "/api/layouts":
            try:
                with open(os.path.join(self.state, "layouts.json"), "rb") as f:
                    body = f.read()
            except OSError:
                body = b"{}"
            self.send(200, body, "application/json")
        elif path in VENDOR:
            name, ctype = VENDOR[path]
            with open(os.path.join(STATIC, name), "rb") as f:
                self.send(200, f.read(), ctype, [("Cache-Control", "max-age=31536000, immutable")])
        elif KATEX_FILE.fullmatch(path):
            name = path[len("/vendor/") :]
            try:
                with open(os.path.join(STATIC, "vendor", name), "rb") as f:
                    body = f.read()
            except OSError:
                self.send(404, b"Not found", "text/plain")
                return
            ctype = KATEX_TYPES[os.path.splitext(name)[1]]
            self.send(200, body, ctype, [("Cache-Control", "max-age=31536000, immutable")])
        elif path in FILES:
            name, ctype = FILES[path]
            with open(os.path.join(STATIC, name), "rb") as f:
                self.send(200, f.read(), ctype)
        elif ICON.fullmatch(path):
            # (The icons that the dotfiles' pages share, bin/ui/icons: each a file, which the
            # page draws with `<use href="icons/NAME.svg#i">`, in the colour of its text.)
            try:
                with open(os.path.join(ICONS, path.rsplit("/", 1)[1]), "rb") as f:
                    self.send(200, f.read(), "image/svg+xml")
            except OSError:
                self.send(404, b"Not found", "text/plain")
        else:
            self.send(404, b"Not found", "text/plain")

    do_HEAD = do_GET

    def do_PUT(self):
        # The layouts of the plots that the user saved under names: the page sends all of
        # them when one is saved or deleted, and they are kept as they are sent.
        if self.path.split("?", 1)[0] != "/api/layouts":
            self.send(404, b"Not found", "text/plain")
            return
        try:
            size = int(self.headers.get("Content-Length", 0))
            if not 0 < size <= LAYOUTS_MOST:
                raise ValueError("too long")
            body = self.rfile.read(size)
            if not isinstance(json.loads(body), dict):
                raise ValueError("not an object")
            os.makedirs(self.state, exist_ok=True)
            path = os.path.join(self.state, "layouts.json")
            with open(path + ".tmp", "wb") as f:
                f.write(body)
            os.replace(path + ".tmp", path)
        except (ValueError, OSError) as e:
            self.send(400, str(e).encode(), "text/plain")
            return
        self.send(200, b"{}", "application/json")

    def log_message(self, *args):
        pass


def main():
    p = argparse.ArgumentParser(
        prog="gui control_plots",
        description="Show the Bode plot, the Nyquist plot, the Nichols chart, the root locus and "
        "the time responses of the transfer functions that Julia sends with control_plots(G) "
        "(using ControlPlots).",
    )
    p.add_argument(
        "--local",
        action="store_true",
        help="serve the page from this command until Ctrl+C, not at http://control_plots.localhost",
    )
    p.add_argument(
        "--port",
        type=int,
        default=0,
        help="with --local: port on 127.0.0.1 (default: any free one)",
    )
    p.add_argument(
        "--dir",
        default=STATE,
        help="where Julia writes the transfer functions (default: ~/.local/state/control_plots; "
        "another implies --local)",
    )
    p.add_argument("--no-browser", action="store_true", help="only print the address")
    p.add_argument(
        "--dump", action="store_true", help="print what Julia sent last as JSON and exit"
    )
    args = p.parse_args()

    if args.dump:
        try:
            json.dump(json.loads(plots(args.dir)[0]), sys.stdout, indent=1)
        except ValueError as e:
            sys.exit(f"gui control_plots: {os.path.join(args.dir, 'plots.json')} is not JSON: {e}")
        print()
        return
    Handler.state = args.dir
    local = args.local or args.port or args.dir != STATE
    if not local and serve.hosted():
        serve.open_page("control_plots", "Control plots", not args.no_browser)
        return
    serve.start("control_plots", Handler, args.port).run("Control plots", not args.no_browser)


if __name__ == "__main__":
    main()
