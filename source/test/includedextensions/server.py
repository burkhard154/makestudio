"""Web server for run.ps1. Writes its two ports into the file argv[1]."""
import gzip
import json
import sys
import threading
import time
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer


class Handler(BaseHTTPRequestHandler):
    def log_message(self, *args):
        pass

    def answer(self, status, body=b"", headers=()):
        self.send_response(status)
        headers = dict(headers)
        headers.setdefault("Content-Length", str(len(body)))
        for name, value in headers.items():
            self.send_header(name, value)
        self.end_headers()
        self.wfile.write(body)

    def handle_all(self):
        length = int(self.headers.get("Content-Length") or 0)
        body = self.rfile.read(length)
        path = self.path.split("?")[0]
        other = f"http://localhost:{ports[1] if self.server.server_port == ports[0] else ports[0]}"
        if path == "/echo":
            data = {
                "method": self.command,
                "query": self.path.partition("?")[2],
                "headers": {k.lower(): v for k, v in self.headers.items() if k.lower() not in ("authorization", "x-api-key")},
                # backwards, because Make Studio does not return passwords
                "secret": (self.headers.get("Authorization") or self.headers.get("X-API-Key") or "")[::-1],
                "body": body.decode("utf-8", "replace"),
                "size": len(body),
            }
            self.answer(200, json.dumps(data).encode(), {"Content-Type": "application/json"})
        elif path == "/umlaut":
            self.answer(200, "Grüße".encode("latin1"), {"Content-Type": 'text/plain; charset="iso-8859-1"'})
        elif path == "/utf8":
            self.answer(200, "Grüße €".encode())
        elif path == "/gzip":
            self.answer(200, gzip.compress(b"packed" * 1000), {"Content-Encoding": "gzip"})
        elif path == "/file":
            self.answer(200, bytes(range(256)) * 4000)
        elif path == "/short":
            self.answer(200, b"abc", {"Content-Length": "1000"})
        elif path == "/chunks":
            self.protocol_version = "HTTP/1.1"
            self.send_response(200)
            self.send_header("Transfer-Encoding", "chunked")
            self.end_headers()
            self.wfile.write(b"5\r\nhello\r\n")  # and no end
            self.close_connection = True
        elif path == "/slow":
            time.sleep(6)
            self.answer(200, b"late")
        elif path == "/stops":
            self.send_response(200)
            self.send_header("Content-Length", "1000")
            self.end_headers()
            self.wfile.write(b"abc")
            self.wfile.flush()
            time.sleep(6)
        elif path == "/missing":
            self.answer(404, b'{"message": "no\n such   thing"}')
        elif path == "/same":
            self.answer(302, headers={"Location": "/echo"})
        elif path == "/keep":
            self.answer(307, headers={"Location": "/echo"})
        elif path == "/other":
            self.answer(302, headers={"Location": other + "/echo"})
        elif path == "/file-url":
            self.answer(302, headers={"Location": "file:///C:/Windows/win.ini"})
        elif path == "/circle":
            self.answer(302, headers={"Location": "/circle"})
        else:
            self.answer(500, b"unknown " + path.encode())

    do_GET = do_POST = do_PUT = do_PATCH = do_DELETE = handle_all


servers = [ThreadingHTTPServer(("127.0.0.1", 0), Handler) for _ in range(2)]
ports = [s.server_port for s in servers]
for s in servers:
    threading.Thread(target=s.serve_forever, daemon=True).start()
with open(sys.argv[1], "w") as f:
    f.write(" ".join(map(str, ports)))
time.sleep(100)
