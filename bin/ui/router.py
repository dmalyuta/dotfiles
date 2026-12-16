#!/usr/bin/env python3
"""The gui tools' pages by name: http://NAME.localhost for tool NAME, http://gui.localhost
for the list of them.

A browser takes any name under .localhost for this machine, and asks its port 80. There
scripts/systemd/gui-proxy.socket listens (as root, for the port) and passes every connection on
to this, which the user unit gui-router.socket (config/systemd-user) starts when the first one
comes. This reads which name a connection asks for (the Host header of its first request), and
passes it on in turn:

  gui.localhost    answered here: the list of the tools, home/static/ (also for localhost)
  NAME.localhost   to the server of tool NAME (ui/NAME/, see ../gui), on the socket of the user
                   unit gui@NAME.socket, which this starts if need be, and which starts the
                   server. A new tool needs nothing more than its directory.
  another of PAGES to the page of another program, on its own port (Syncthing)

Everything else is refused, so a foreign name that was made to resolve to this machine gets
nowhere. Like the tools' servers (see serve.py) this stops when nothing has asked it anything for
a while, and is started again by the next connection.
"""

import argparse
import glob
import html
import os
import re
import select
import socket
import subprocess
import sys
import threading
import zlib

import serve

HERE = os.path.dirname(os.path.abspath(__file__))
HOME = os.path.join(HERE, "home", "static")
# The files of the list's page, see FILES in the tools' servers.
FILES = {
    "/": (os.path.join(HOME, "index.html"), "text/html; charset=utf-8"),
    "/index.html": (os.path.join(HOME, "index.html"), "text/html; charset=utf-8"),
    "/app.js": (os.path.join(HOME, "app.js"), "text/javascript; charset=utf-8"),
    "/style.css": (os.path.join(HOME, "style.css"), "text/css; charset=utf-8"),
    "/theme.css": (os.path.join(HERE, "theme.css"), "text/css; charset=utf-8"),
    "/ui.js": (os.path.join(HERE, "ui.js"), "text/javascript; charset=utf-8"),
}
# Pages of other programs, to list and to pass on to: the name before .localhost, with the
# title, what it is in a few words, and where its own server listens.
PAGES = {
    "syncthing": ("Syncthing", "Folders kept the same on all my machines", ("127.0.0.1", 8384)),
}
# The order of the list: these first, then the rest by name.
ORDER = ["scan_image", "control_plots", "syncthing", "refresh_stats", "sleep_stats"]
# The tools' sockets, see config/systemd-user/gui@.socket.
SOCKETS = os.path.join(os.environ.get("XDG_RUNTIME_DIR") or f"/run/user/{os.getuid()}", "gui")


def tools():
    """The tools: for each name the file it is started with, as ../gui finds it."""
    found = {}
    for name in sorted(os.listdir(HERE)):
        for entry in (
            os.path.join(HERE, name, name + ".py"),
            os.path.join(HERE, name, "server.py"),
        ):
            if os.path.isfile(entry):
                found[name] = entry
                break
    return found


def read(path):
    try:
        with open(path, encoding="utf-8", errors="replace") as f:
            return f.read()
    except OSError:
        return ""


def missing(entry):
    """What the tool started with the file `entry` needs and this machine lacks, or None: the
    pattern of its line "# gui-if: PATTERN", if no file matches it (a tool about the battery, on
    a machine without one). Such a tool is not listed, and its page is refused."""
    needs = re.search(r"^# gui-if: *(.+?) *$", "\n".join(read(entry).splitlines()[:40]), re.M)
    return needs[1] if needs and not glob.glob(needs[1]) else None


def listed():
    """What the list shows: (name, title, what it is) of each tool and each of PAGES, in the
    order of ORDER. A tool's title is its page's, each word with a capital, and what it is the
    "# gui:" line of the file it is started with. A tool that has nothing to show on this
    machine is left out, see missing."""
    out = []
    for name, entry in tools().items():
        if missing(entry):
            continue
        head = "\n".join(read(entry).splitlines()[:40])
        title = re.search(
            r"<title>(.*?)</title>", read(os.path.join(HERE, name, "static", "index.html")), re.S
        )
        title = html.unescape(title[1].strip()) if title else name
        about = re.search(r"^# gui: *(.*)$", head, re.M)
        about = about[1].strip() if about else ""
        if about.lower().startswith(title.lower() + ":"):  # (not the title again)
            about = about[len(title) + 1 :].strip()
        out.append(
            (
                name,
                " ".join(w[:1].upper() + w[1:] for w in title.split()),
                about[:1].upper() + about[1:],
            )
        )
    out += [(name, title, about) for name, (title, about, _) in PAGES.items()]
    return sorted(
        out, key=lambda page: (ORDER.index(page[0]) if page[0] in ORDER else len(ORDER), page[0])
    )


def home_page(port):
    """The list's page: index.html with a button for each page, which links to it (on the port
    that this was asked on, if not the usual one)."""
    links = "".join(
        f'    <a class="go" href="http://{html.escape(name)}.localhost{port}/" '
        f'data-tip="{html.escape(about)}">'
        f"<span>{html.escape(title)}</span></a>\n"
        for name, title, about in listed()
    )
    return read(FILES["/"][0]).replace("<!-- tools -->\n", links).encode()


def reply(conn, status, body, content_type="text/plain; charset=utf-8", headers=()):
    head = [
        f"HTTP/1.1 {status}",
        f"Content-Type: {content_type}",
        f"Content-Length: {len(body)}",
        "Connection: close",
        *headers,
    ]
    conn.sendall("\r\n".join(head).encode() + b"\r\n\r\n" + body)


def answer_home(conn, lines, port):
    """Answer a request for the list's page: its files, kept by the browser for as long as
    they stay as they are (which it asks each time, with the ETag)."""
    method, _, rest = lines[0].partition(" ")
    path = rest.split(" ")[0].split("?")[0]
    if method not in ("GET", "HEAD"):
        return reply(conn, "405 Method Not Allowed", b"Only to read\n")
    if path == "/ping":  # serve.hosted asks this
        return reply(conn, "200 OK", b"gui\n")
    if path not in FILES:
        return reply(conn, "404 Not Found", b"Not found\n")
    file, content_type = FILES[path]
    try:
        body = home_page(port) if file == FILES["/"][0] else open(file, "rb").read()
    except OSError:
        return reply(conn, "404 Not Found", b"Not found\n")
    tag = f'"{zlib.crc32(body):x}"'
    headers = ["Cache-Control: no-cache", f"ETag: {tag}"]
    asked = next(
        (l.split(":", 1)[1].strip() for l in lines[1:] if l.lower().startswith("if-none-match:")),
        None,
    )
    if asked == tag:
        return conn.sendall(
            (
                "HTTP/1.1 304 Not Modified\r\nConnection: close\r\n"
                + "\r\n".join(headers)
                + "\r\n\r\n"
            ).encode()
        )
    reply(conn, "200 OK", b"" if method == "HEAD" else body, content_type, headers)


def tool_socket(name):
    """A connection to the server of tool `name`. OSError if there is none to be had."""
    path = os.path.join(SOCKETS, name + ".sock")
    for again in (False, True):
        to = socket.socket(socket.AF_UNIX)
        try:
            to.connect(path)
            return to
        except OSError:
            to.close()
            if again:
                raise
        # Its socket isn't there yet (the first time since login), or was given up.
        try:
            subprocess.run(
                ["systemctl", "--user", "start", f"gui@{name}.socket"],
                timeout=20,
                stdout=subprocess.DEVNULL,
                stderr=subprocess.DEVNULL,
            )
        except subprocess.SubprocessError as e:
            raise OSError(str(e)) from e


def pipe(a, b):
    """Pass on what each of the two connections sends to the other, until both have ended."""
    other, left = {a: b, b: a}, {a, b}
    while left:
        for s in select.select(list(left), [], [])[0]:
            try:
                data = s.recv(65536)
            except OSError:
                return
            try:
                if data:
                    other[s].sendall(data)
                else:
                    left.discard(s)
                    other[s].shutdown(socket.SHUT_WR)
            except OSError:
                return


def handle(conn):
    to = None
    try:
        # The first request's head says which page this connection is for: a browser keeps a
        # connection to one address.
        conn.settimeout(30)
        head = b""
        while b"\r\n\r\n" not in head:
            data = conn.recv(65536)
            if not data or len(head) > 65536:
                return
            head += data
        conn.settimeout(None)
        lines = head.split(b"\r\n\r\n")[0].decode("latin-1").split("\r\n")
        host = next(
            (
                l.split(":", 1)[1].strip().lower()
                for l in lines[1:]
                if l.lower().startswith("host:")
            ),
            "",
        )
        name = serve.host_name(host)
        port = host[len(name) :] if re.fullmatch(r":\d+", host[len(name) :]) else ""
        if name in ("localhost", "127.0.0.1", "[::1]"):
            name = "gui"
        elif name.endswith(".localhost"):
            name = name[: -len(".localhost")]
        else:
            return reply(conn, "403 Forbidden", b"Only for the pages at .localhost\n")
        if name == "gui":
            return answer_home(conn, lines, port)
        try:
            if name in PAGES:
                to = socket.create_connection(PAGES[name][2], timeout=10)
                to.settimeout(None)
            elif re.fullmatch(r"[a-z0-9_-]+", name) and name in tools():
                lacks = missing(tools()[name])
                if lacks:
                    return reply(
                        conn,
                        "404 Not Found",
                        (
                            f"gui {name} has nothing to show on this machine: there is no {lacks}\n"
                        ).encode(),
                    )
                to = tool_socket(name)
            else:
                return reply(
                    conn,
                    "404 Not Found",
                    (
                        f"No page called {name}. "
                        f"The pages are listed at http://gui.localhost{port}/\n"
                    ).encode(),
                )
        except OSError as e:
            what = PAGES[name][0] if name in PAGES else f"gui {name}"
            return reply(
                conn, "502 Bad Gateway", f"{what} doesn't answer ({e.strerror or e}).\n".encode()
            )
        to.sendall(head)
        pipe(conn, to)
    except OSError:
        pass
    finally:
        for s in (conn, to):
            if s:
                s.close()


def main():
    p = argparse.ArgumentParser(
        prog="router.py",
        description="Serve the gui tools' pages by name, at http://NAME.localhost. Started by "
        "the user unit gui-router.socket, see `gui help`.",
    )
    p.add_argument(
        "--port",
        type=int,
        default=8380,
        help="without systemd: the port on 127.0.0.1 to listen on (default: %(default)s)",
    )
    args = p.parse_args()
    sock = serve.activated()
    idle = serve.IDLE if sock else None
    if not sock:
        sock = socket.create_server(("127.0.0.1", args.port))
        print(f"The pages are at http://gui.localhost:{args.port}/ (Ctrl+C to stop)", flush=True)
    sock.settimeout(idle)
    active, lock = [0], threading.Lock()

    def run(conn):
        try:
            handle(conn)
        finally:
            with lock:
                active[0] -= 1

    while True:
        try:
            conn, _ = sock.accept()
        except TimeoutError:
            with lock:
                if not active[0]:
                    return  # idle: the next connection starts this again
            continue
        except KeyboardInterrupt:
            print()
            return
        with lock:
            active[0] += 1
        threading.Thread(target=run, args=(conn,), daemon=True).start()


if __name__ == "__main__":
    main()
