"""Local HTTP fixture for the S3 transfer pool."""

from collections import Counter
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
import json
from threading import Lock
import time
from urllib.parse import urlsplit


class Handler(BaseHTTPRequestHandler):
    counts = {"PUT": Counter(), "GET": Counter()}
    active = Counter()
    peak = Counter()
    objects = {}
    lock = Lock()

    def log_message(self, *_args):
        pass

    def respond(self, status, body=b""):
        self.send_response(status)
        self.send_header("Content-Length", str(len(body)))
        self.end_headers()
        self.wfile.write(body)

    def transfer(self):
        key = urlsplit(self.path).path.rsplit("/", 1)[-1]
        method = self.command
        with self.lock:
            self.counts[method][key] += 1
            attempt = self.counts[method][key]
            self.active[method] += 1
            self.peak[method] = max(self.peak[method], self.active[method])
        try:
            time.sleep(0.1)
            if method == "PUT":
                body = self.rfile.read(int(self.headers["Content-Length"]))
            status, payload = 200, b""
            if key == "forbidden":
                status = 403
            elif key == "unavailable":
                status = 503
            elif key in ("429", "503") and attempt == 1:
                status, payload = int(key), b"retry this request"
            elif method == "PUT":
                self.objects[key] = body
            else:
                payload = self.objects[key]
        finally:
            with self.lock:
                self.active[method] -= 1
        self.respond(status, payload)

    do_PUT = transfer

    def do_GET(self):
        if self.path == "/stats":
            stats = {"counts": self.counts, "peak": self.peak}
            self.respond(200, json.dumps(stats).encode())
        else:
            self.transfer()


with ThreadingHTTPServer(("127.0.0.1", 0), Handler) as server:
    print(server.server_port, flush=True)
    server.serve_forever()
