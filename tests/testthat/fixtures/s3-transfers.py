"""Local HTTP fixture for the S3 transfer pool."""

from base64 import b64encode
from collections import Counter
from hashlib import md5
from http.server import BaseHTTPRequestHandler
import json
from socketserver import ThreadingTCPServer
from threading import Event, Lock
import time
from urllib.parse import parse_qs, urlsplit


class Handler(BaseHTTPRequestHandler):
    counts = {"PUT": Counter(), "GET": Counter()}
    active = Counter()
    peak = Counter()
    objects = {}
    clock = 0
    lock = Lock()
    uploading = Event()

    def log_message(self, *_args):
        pass

    def respond(self, status, body=b""):
        self.send_response(status)
        self.send_header("Content-Length", str(len(body)))
        self.end_headers()
        self.wfile.write(body)

    def transfer(self):
        url = urlsplit(self.path)
        key = url.path.rsplit("/", 1)[-1]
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
                checksum = b64encode(md5(body).digest()).decode("ascii")
                signed = parse_qs(url.query).get("signature")
                if signed != [checksum] or self.headers.get("Content-MD5") != checksum:
                    return self.respond(400)
                if key == "slow":
                    self.uploading.set()
                    time.sleep(0.4)
                elif key == "quick":
                    self.uploading.wait(3)
            # A sequential attempt can outlast the next queued URL.
            expires = parse_qs(url.query).get("expires")
            if expires:
                if int(expires[0]) <= Handler.clock:
                    return self.respond(403)
                Handler.clock += 901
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
        if self.path == "/clock":
            self.respond(200, str(Handler.clock).encode())
        elif self.path == "/stats":
            stats = {"counts": self.counts, "peak": self.peak, "active": self.active}
            self.respond(200, json.dumps(stats).encode())
        else:
            self.transfer()


# HTTPServer does an unnecessary reverse lookup before reporting the port.
with ThreadingTCPServer(("127.0.0.1", 0), Handler) as server:
    print(server.server_address[1], flush=True)
    server.serve_forever()
