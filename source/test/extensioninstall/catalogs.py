"""Creates the catalogs for run.ps1 in the folder argv[1] and serves them.

The port is written to the file argv[2]."""
import hashlib
import io
import json
import sys
import time
import threading
import zipfile
from http.server import SimpleHTTPRequestHandler, ThreadingHTTPServer
from pathlib import Path

root = Path(sys.argv[1])
HELLO = b'makestudio 5\n\ndescription "Says hello"\nresult TEXT\nset TEXT = "%s"\n'


def package(files):
    buffer = io.BytesIO()
    with zipfile.ZipFile(buffer, "w", zipfile.ZIP_DEFLATED) as z:
        for name, data in files:
            # the same time in all versions: a changed file has to be noticed anyway
            info = zipfile.ZipInfo("x")
            info.filename = name
            z.writestr(info, data, zipfile.ZIP_DEFLATED)
    return buffer.getvalue()


def catalog(name, *extensions, **root_values):
    folder = root / name
    (folder / "packages").mkdir(parents=True)
    entries = []
    for extension, version, files, *changes in extensions:
        data = package(files)
        file = f"packages/{extension}-{version}.zip"
        (folder / file).write_bytes(data)
        entry = {
            "name": extension, "version": version, "description": f"Test {extension}", "author": "A\x1b[31m",
            "package": file, "sha256": hashlib.sha256(data).hexdigest(),
        }
        entries.append({**entry, **(changes[0] if changes else {})})
    data = {"format": 1, "extensions": entries, **root_values}
    (folder / "catalog.json").write_text(json.dumps(data), "utf-8")


v1 = ("greet", "1.9", [("hello.ms", HELLO % b"one"), ("sub/data.txt", b"data"), ("sub/old.txt", b"old")])
v2 = ("greet", "1.10", [("hello.ms", HELLO % b"two"), ("sub/data.txt", b"data")])
other = ("other", "1.0", [("run.ms", HELLO % b"other")])
catalog("one", v1, other)
catalog("two", v2, other)
bad = {
    "badhash": (*other, {"sha256": "0" * 64}),
    "badname": (*other, {"name": "../other"}),
    "badpackage": (*other, {"package": "../one/packages/other-1.0.zip"}),
    "badaddress": (*other, {"package": "https://example.com/x.zip"}),
    "badversion": (*other, {"version": "1.x"}),
    "slip": ("other", "1.0", [("run.ms", HELLO % b"x"), ("../../evil.txt", b"x")]),
    "slip2": ("other", "1.0", [("run.ms", HELLO % b"x"), ("..\\..\\evil.txt", b"x")]),
    "absolute": ("other", "1.0", [("run.ms", HELLO % b"x"), ("C:/evil.txt", b"x")]),
    "stream": ("other", "1.0", [("run.ms", HELLO % b"x"), ("a.txt:evil", b"x")]),
    "device": ("other", "1.0", [("run.ms", HELLO % b"x"), ("nul.txt", b"x")]),
    "twice": ("other", "1.0", [("run.ms", HELLO % b"x"), ("RUN.ms", b"x")]),
    "record": ("other", "1.0", [("run.ms", HELLO % b"x"), ("installed.json", b"{}")]),
    "empty": ("other", "1.0", [("readme.txt", b"x")]),
    "broken": ("other", "1.0", [("run.ms", b'makestudio 5\n\ninput A = 1\n  type: planet\n')]),
    "body": ("other", "1.0", [("run.ms", HELLO % b"x" + b'\nset A = "x\n')]),
    "used": ("zip", "1.0", [("run.ms", HELLO % b"x")]),
    "included": ("http", "1.0", [("run.ms", HELLO % b"x")]),
}
for name, extension in bad.items():
    catalog(name, extension)
catalog("body2", ("greet", "2.0", [("hello.ms", HELLO % b"three" + b'\nset A = "x\n')]))
# commands of the same extension and of one which is installed later
catalog("refers", ("greet", "2.0", [("hello.ms", b'makestudio 5\n\ngreet.second "x"\n'), ("again.ms", b'makestudio 5\n\nuse "."\ngreet.second "x"\n'),
        ("second.ms", b'makestudio 5\n\ninput A\n'), ("later.ms", b'makestudio 5\n\nnotthere.run "x"\n')]))
catalog("newer", other, format=2)
catalog("double", other, other)
# the second update works although the first one does not
catalog("partly", (*v2, {"sha256": "0" * 64}), ("other", "2.0", [("run.ms", HELLO % b"other2")]))
(root / "nojson").mkdir()
(root / "nojson" / "catalog.json").write_text("<html>")


class Handler(SimpleHTTPRequestHandler):
    def __init__(self, *args):
        super().__init__(*args, directory=str(root))

    def log_message(self, *args):
        pass

    def do_GET(self):
        targets = {"/moved/catalog.json": "/one/catalog.json", "/insecure/catalog.json": "http://example.com/catalog.json",
                   "/file/catalog.json": "file:///C:/Windows/win.ini", "/circle/catalog.json": "/circle/catalog.json"}
        if self.path in targets:
            self.send_response(302)
            self.send_header("Location", targets[self.path])
            self.end_headers()
        elif self.path == "/huge/catalog.json":
            self.send_response(200)
            self.end_headers()
            try:
                for _ in range(200):
                    self.wfile.write(b" " * 100000)
            except OSError:
                pass  # Make Studio stops the download
        else:
            super().do_GET()


server = ThreadingHTTPServer(("127.0.0.1", 0), Handler)
threading.Thread(target=server.serve_forever, daemon=True).start()
Path(sys.argv[2]).write_text(str(server.server_port))
time.sleep(100)
