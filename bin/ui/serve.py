"""What the servers of the gui tools share: how each one listens, and when it stops.

A tool's page is at http://NAME.localhost at any time, without a command left running: the
user unit gui@NAME.socket (config/systemd-user) starts `gui NAME` when the page is asked for,
through router.py, and hands it the socket to serve. Started so, the server stops once nothing
has asked it anything for IDLE seconds: a page asks only while its tab shows, so a tool that
isn't looked at costs nothing, and the next request starts it again.

Started from a shell, `gui NAME` only opens that page. Where the pages aren't set up (provision
does that), or with --local or --port, it serves the page itself, on a port of 127.0.0.1, until
Ctrl+C.

Either way a server answers its own page only: a request must name it by one of its own
addresses (which keeps out a foreign name that was made to resolve to this machine), and one
that another site's page makes is refused, but for a link to it.
"""

import http.client
import os
import socket
import sys
import threading
import time
import webbrowser
from http.server import ThreadingHTTPServer

# Seconds without a request after which a server that systemd started stops.
IDLE = float(os.environ.get("GUI_IDLE_SECONDS", 600))
# Where the pages are asked for: the port that scripts/systemd/gui-proxy.socket listens on.
FRONT = ("127.0.0.1", 80)


def address(name):
    return f"http://{name}.localhost/"


_handed = []  # the socket of activated(), once it was asked for


def activated():
    """The socket that systemd started this process to serve, or None if it was not."""
    if not _handed:
        try:
            ours = (
                int(os.environ.get("LISTEN_PID", 0)) == os.getpid()
                and int(os.environ.get("LISTEN_FDS", 0)) >= 1
            )
        except ValueError:
            ours = False
        if ours:
            os.set_inheritable(
                3, True
            )  # (also for the server that takes this one's place, see scan_image)
        _handed.append(socket.socket(fileno=3) if ours else None)
    return _handed[0]


def ask(name, method="GET", path="/", body=None, timeout=5):
    """Ask the page of `name` at its .localhost address: the status and the body of the reply.
    OSError (http.client's errors are made one) if there is no answer."""
    conn = http.client.HTTPConnection(*FRONT, timeout=timeout)
    try:
        conn.request(method, path, body, {"Host": f"{name}.localhost"})
        reply = conn.getresponse()
        return reply.status, reply.read()
    except http.client.HTTPException as e:
        raise OSError(str(e)) from e
    finally:
        conn.close()


def hosted():
    """Whether the pages are at their .localhost addresses on this machine: the router answers."""
    if activated():
        return False  # this is one of them
    try:
        status, body = ask("gui", path="/ping", timeout=3)
    except OSError:
        return False
    return status == 200 and body.strip() == b"gui"


def open_page(name, title, browser=True):
    """Say where the page of `name` is, and open it."""
    print(f"{title} is at {address(name)}", flush=True)
    if browser:
        webbrowser.open(address(name))


def host_name(host):
    """The Host header's name, without the port."""
    host = host.strip().lower()
    return host[: host.find("]") + 1] if host.startswith("[") else host.split(":")[0]


class Guarded:
    """Before a handler's class: refuses the requests that are not the tool's own page's."""

    tool = None

    def parse_request(self):
        if not super().parse_request():
            return False
        if self.own():
            return True
        self.send_error(403, "Not a request of this page")
        return False

    def own(self):
        host = self.headers.get("Host", "")
        if host_name(host) not in (f"{self.tool}.localhost", "localhost", "127.0.0.1", "[::1]"):
            return False
        origin = self.headers.get("Origin")
        if origin is not None and origin.lower() != "http://" + host.strip().lower():
            return False
        site = self.headers.get("Sec-Fetch-Site")
        if site not in (None, "same-origin", "none"):
            # From another site only a link here is followed (as from http://gui.localhost).
            return self.command == "GET" and self.headers.get("Sec-Fetch-Mode") == "navigate"
        return True

    def log_message(self, *args):
        pass


class Server(ThreadingHTTPServer):
    daemon_threads = True

    def __init__(self, handler, sock=None, port=0):
        self.hosted = sock is not None
        self.active, self.last, self.lock = 0, time.monotonic(), threading.Lock()
        if sock is None:
            super().__init__(("127.0.0.1", port), handler)
            self.url = f"http://127.0.0.1:{self.server_address[1]}/"
        else:
            super().__init__(("127.0.0.1", 0), handler, bind_and_activate=False)
            self.socket.close()
            self.socket, self.server_address = sock, sock.getsockname()
            self.url = address(handler.tool)

    def process_request(self, request, client_address):
        with self.lock:
            self.active += 1
            self.last = time.monotonic()
        super().process_request(request, client_address)

    def process_request_thread(self, request, client_address):
        try:
            super().process_request_thread(request, client_address)
        finally:
            with self.lock:
                self.active -= 1
                self.last = time.monotonic()

    def serve(self, idle=None):
        """Answer requests, until none came or was worked on for `idle` seconds (for ever
        without). Sleeps between them: nothing is polled."""
        self.timeout = idle
        while True:
            self.handle_request()
            with self.lock:
                if idle and not self.active and time.monotonic() - self.last >= idle:
                    return

    def run(self, title, browser=True):
        """Serve the page: until it is idle if systemd started this, else until Ctrl+C, after
        saying where the page is and opening it."""
        if self.hosted:
            self.serve(IDLE)
            return
        print(f"{title} at {self.url} (Ctrl+C to stop)", flush=True)
        if browser:
            threading.Thread(target=webbrowser.open, args=(self.url,), daemon=True).start()
        try:
            self.serve()
        except KeyboardInterrupt:
            print()


def start(name, handler, port=0, or_any=False):
    """The server of tool `name`, answering with `handler`: on the socket that systemd handed
    over, else on `port` of 127.0.0.1 (0: any free one; with or_any, also if `port` is taken)."""
    guarded = type(handler.__name__, (Guarded, handler), {"tool": name})
    sock = activated()
    if sock:
        return Server(guarded, sock)
    try:
        return Server(guarded, port=port)
    except OSError as e:
        if not or_any:
            sys.exit(f"gui {name}: can't listen on port {port}: {e.strerror}")
    return Server(guarded, port=0)
