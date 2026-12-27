"""Tests of the MCP server, see run.ps1."""
import json, os, re, subprocess, sys, tempfile, threading, queue, glob, shutil, time

MS = sys.argv[1]
MODERN = "2026-07-28"
META = {"io.modelcontextprotocol/protocolVersion": MODERN,
        "io.modelcontextprotocol/clientCapabilities": {}}
TOOLS = ["find_commands", "describe_command", "guide", "read_script",
         "describe_script", "check_script"]
failed = passed = 0


def check(name, ok, info=""):
    global failed, passed
    if ok:
        passed += 1
    else:
        failed += 1
        print("FAILED", name, str(info)[:900])


class Server:
    def __init__(self, *folders, option="/mcp", cwd=None):
        self.p = subprocess.Popen([MS, option, *folders], cwd=cwd,
                                  stdin=subprocess.PIPE, stdout=subprocess.PIPE,
                                  stderr=subprocess.PIPE)
        self.q = queue.Queue()
        self.id = 0
        self.modern = True
        threading.Thread(target=self.read, daemon=True).start()

    def read(self):
        for line in self.p.stdout:
            self.q.put(line)
        self.q.put(None)

    def raw(self, data):
        self.p.stdin.write(data)
        self.p.stdin.flush()

    def answer(self, timeout=30):
        line = self.q.get(timeout=timeout)
        return None if line is None else json.loads(line.decode("utf-8"))

    def send(self, method, params=None, **more):
        self.id += 1
        m = {"jsonrpc": "2.0", "id": self.id, "method": method}
        params = dict(params or {})
        if self.modern:
            params["_meta"] = META
        m["params"] = params
        m.update(more)
        self.raw((json.dumps(m, ensure_ascii=False) + "\n").encode("utf-8"))
        return m["id"]

    def request(self, method, params=None, **more):
        i = self.send(method, params, **more)
        a = self.answer()
        check(method + " id", a and a.get("id") == i, a)
        return a

    def call(self, tool, **arguments):
        r = self.request("tools/call", {"name": tool, "arguments": arguments})
        r = r.get("result", {"content": [{"text": str(r)}], "isError": None})
        return r["content"][0]["text"], r["isError"], r.get("structuredContent")

    def call_all(self, calls):
        """Several calls at the same time, results in the same order"""
        ids = [self.send("tools/call", {"name": t, "arguments": a}) for t, a in calls]
        answers = {a["id"]: a["result"] for a in (self.answer(60) for _ in calls)}
        return [answers[i] for i in ids]

    def close(self):
        self.p.stdin.close()
        start = time.time()
        code = self.p.wait(20)
        return code, time.time() - start


root = tempfile.mkdtemp(prefix="ms mcp ä ")
work = os.path.join(root, "scripts")
other = os.path.join(root, "other")
os.makedirs(os.path.join(work, "sub"))
os.makedirs(other)
os.makedirs(os.path.join(root, "scripts2"))


def write(name, text):
    with open(os.path.join(root, name), "w", encoding="utf-8", newline="\n") as f:
        f.write("makestudio 5\n\n" + text)


write("scripts/good.ms", 'description "Größe € 漢字"\ninput NAME\n  description: "Name, für alle"\n'
      'secret PW from "mcp-test-missing"\nresult OUT\nset OUT = "%NAME%"\n')
write("scripts/bad.ms", 'set A = "1"\n\nnonsense.command "x"\n')
write("scripts/plugin.ms", 'nothere.hello "x"\n')
write("scripts/missing.ms", 'python-file "nothere.py"\n')
write("scripts/long.ms", "".join(f'set A = "{i}"\n' for i in range(2000)))
write("other/secret.ms", 'set A = "outside"\n')
write("scripts2/near.ms", 'set A = "outside"\n')
with open(os.path.join(work, "text.txt"), "w") as f:
    f.write("outside")
subprocess.run([MS, "/convert", os.path.join(work, "good.ms"),
                os.path.join(work, "old.jmk")], capture_output=True)
has_link = subprocess.run(["cmd", "/c", "mklink", "/J", os.path.join(work, "link"),
                           other], capture_output=True).returncode == 0
before = sorted(glob.glob(root + "/**", recursive=True))
temp_before = set(glob.glob(os.path.join(tempfile.gettempdir(), "makestudio-mcp-*")))

# ---- protocol of July 2026
s = Server(work)
r = s.request("server/discover")["result"]
check("discover", r["supportedVersions"] == [MODERN] and "tools" in r["capabilities"]
      and r["resultType"] == "complete" and r["ttlMs"] > 0 and r["cacheScope"] == "public"
      and r["instructions"], r)
check("server info", r["_meta"]["io.modelcontextprotocol/serverInfo"]["name"] == "makestudio", r)
r = s.request("tools/list")["result"]
check("tools", [t["name"] for t in r["tools"]] == TOOLS and r["resultType"] == "complete", r)
for t in r["tools"]:
    check(t["name"] + " schema", t["inputSchema"]["type"] == "object"
          and t["annotations"]["readOnlyHint"] is True and t["description"], t)

s.modern = False
r = s.request("tools/list")
check("no version", r["error"]["code"] == -32602, r)
r = s.request("tools/list", {"_meta": {**META, "io.modelcontextprotocol/protocolVersion": "2030-01-01"}})
check("wrong version", r["error"]["code"] == -32022 and r["error"]["data"] ==
      {"supported": [MODERN], "requested": "2030-01-01"}, r)
r = s.request("tools/list", {"_meta": {"io.modelcontextprotocol/protocolVersion": MODERN}})
check("no capabilities", r["error"]["code"] == -32602, r)
s.modern = True

# ---- wrong messages
s.raw(b"no json\n")
r = s.answer()
check("parse error", r["error"]["code"] == -32700 and r["id"] is None, r)
s.raw(b"\xff\xfe\x80\n")
check("no UTF-8", s.answer()["error"]["code"] == -32700)
s.raw(b"[]\n")
check("array", s.answer()["error"]["code"] == -32600)
s.raw(b'{"jsonrpc":"2.0","id":7}\n')
check("no method", s.answer()["error"]["code"] == -32600)
s.raw(b'{"jsonrpc":"2.0","id":{},"method":"tools/list"}\n')
check("wrong id", s.answer()["error"]["code"] == -32600)
s.raw(b'\n\r\n{"jsonrpc":"2.0","method":"notifications/anything"}\n{"jsonrpc":"2.0","id":1,"result":{}}\n')
r = s.request("nothing/here")
check("method not found", r["error"]["code"] == -32601, r)
r = s.request("tools/call", {"name": "nothing"})
check("unknown tool", r["error"]["code"] == -32602, r)
r = s.request("tools/call", {"name": "guide", "arguments": []})
check("arguments no object", r["error"]["code"] == -32602, r)
r = s.request("tools/call", {"arguments": {}})
check("no tool", r["error"]["code"] == -32602, r)
r = s.request("tools/call", {"name": 5})
check("tool is a number", r["error"]["code"] == -32602, r)

# ---- commands
text, err, _ = s.call("find_commands")
names = [l.split(": ")[0] for l in text.splitlines()]
check("all commands", not err and {"if", "copy", "delphi.compile", "python"} <= set(names), text)
check("no command without text", all(re.match(r".+?: \S", l) for l in text.splitlines()), text)
check("no command twice", len(names) == len(set(names)), names)
text, err, _ = s.call("find_commands", query="ZIP folder")
check("find", "zip.folder: " in text and "delphi.compile" not in text, text)
text, err, _ = s.call("find_commands", query="qwertz")
check("find nothing", not err and "No command" in text, text)
text, err, _ = s.call("describe_command", name="zip.folder")
check("describe", not err and "Main value: path" in text and "  update: true or false, default false" in text
      and 'zip.folder "output.zip"' in text, text)
text, err, _ = s.call("describe_command", name="delphi.platform")
check("describe values", "win64" in text, text)
text, err, _ = s.call("describe_command", name="nothing.here")
text, err, _ = s.call("describe_command", name="jvcs.sync")
check("no stored values", not err and '"' not in text and ":" not in text, text)
text, err, _ = s.call("describe_command", name="nothing.here")
check("describe unknown", err and "find_commands" in text, text)
for tool, arguments, part in [
        ("describe_command", {}, '"name" is missing'),
        ("describe_command", {"nme": "x"}, 'Unknown argument "nme"'),
        ("describe_command", {"name": 5}, "wrong type"),
        ("describe_command", {"name": None}, "wrong type"),
        ("read_script", {"path": "good.ms", "first_line": "2"}, "wrong type"),
        ("check_script", {}, '"path" is missing')]:
    text, err, _ = s.call(tool, **arguments)
    check(f"arguments {arguments}", err and part in text, text)

# every command and every example is correct
examples = []
texts = s.call_all([("describe_command", {"name": n}) for n in names])
check("describe all", not any(t["isError"] for t in texts), [n for n, t in zip(names, texts) if t["isError"]])
for t in texts:
    text = t["content"][0]["text"]
    if "\nExample:" in text:
        examples.append(text.split("\nExample:")[1].strip("\n"))
described = [t["content"][0]["text"] for t in texts if "no description" not in t["content"][0]["text"]]
for text in described:
    for line in text.split("\nExample:")[0].split("\n"):
        if re.match(r"  [\w-]+: |Main value", line):
            check("explanation", re.search(r"\. \S", line), text)
check("examples", len(examples) > 55, len(examples))
answers = s.call_all([("check_script", {"text": "makestudio 5\n\n" + e + "\n"}) for e in examples])
bad = [(e, r["structuredContent"]["error"]) for e, r in zip(examples, answers) if not r["structuredContent"]["ok"]
       and "tools" not in r["structuredContent"]["error"]["message"]]
check("examples are correct", not bad, bad)

# ---- guide: its examples are correct too
text, err, _ = s.call("guide")
check("guide", not err and "makestudio 5" in text and "passwords" in text and "{topics}" not in text, text)
topics = [t.strip() for t in text.split("Other topics:")[1].split(",")]
check("topics", len(topics) == 7, topics)
for t in topics:
    text, err, _ = s.call("guide", topic=t.upper())
    check("topic " + t, not err and text.startswith("# " + t), text)
    for code in re.findall(r"```\n(.*?)```", text, re.S):
        if not code.startswith("makestudio"):
            code = "makestudio 5\n\n" + code
        text, err, r = s.call("check_script", text=code)
        check("guide example " + t, r["ok"], text)
text, err, _ = s.call("guide", topic="nothing")
check("no topic", err and "passwords" in text, text)

# ---- scripts
text, err, _ = s.call("read_script", path="good.ms")
check("read", not err and "Größe € 漢字" in text, text)
text, err, _ = s.call("read_script", path="old.jmk")
check("read old format", not err and text.startswith("makestudio 5") and 'set OUT = "%NAME%"' in text, text)
text, err, _ = s.call("read_script", path="long.ms")
check("read long", 'set A = "10"' in text and "continue with first_line 1501" in text, text[-200:])
text, err, _ = s.call("read_script", path="long.ms", first_line=1501)
check("read rest", text.startswith('set A = "1498"') and "continue" not in text, text[:100])
text, err, r = s.call("describe_script", path="good.ms")
check("describe script", not err and r["description"] == "Größe € 漢字" and json.loads(text) == r
      and r["inputs"][0]["name"] == "NAME", text)
text, err, r = s.call("check_script", path="good.ms")
check("check good", not err and r["ok"] and r["warnings"] == [] and json.loads(text) == r, text)
text, err, r = s.call("check_script", path=os.path.join(work, "bad.ms"))
check("check bad", not err and not r["ok"] and r["error"]["line"] == 5, text)
text, err, r = s.call("check_script", path="plugin.ms")
check("missing plugin", not r["ok"] and r["error"]["missing_plugin"] == "nothere", text)
text, err, r = s.call("check_script", path="missing.ms")
check("missing file", r["ok"] and r["warnings"][0]["line"] == 3 and "nothere.py" in r["warnings"][0]["message"], text)
text, err, r = s.call("check_script", path="sub/new.ms", text='makestudio 5\n\npython-file "a.py"\n')
check("check text", r["ok"] and os.path.join(work, "sub", "a.py").lower() in r["warnings"][0]["message"].lower(), text)
text, err, r = s.call("check_script", path="good.ms", text='makestudio 5\n\nif A = \n')
check("text instead of the file", not r["ok"] and r["error"]["line"] == 3, text)
text, err, r = s.call("check_script", text='')
check("empty text", err or not r["ok"], text)
text, err, r = s.call("check_script", path="new.jmk", text='makestudio 5\n')
check("text in the old format", err and "*.ms" in text, text)

# ---- only the allowed folders
paths = ["../other/secret.ms", os.path.join(other, "secret.ms"), "..\\scripts2\\near.ms",
         "//localhost/c$/x.ms", "C:\\x.ms", "text.txt", "good.ms:stream.ms", "\\\\?\\" + os.path.join(other, "secret.ms")]
if has_link:
    paths.append("link/secret.ms")
else:
    print("not tested: link")
calls = [(tool, {"path": p}) for p in paths for tool in ("read_script", "describe_script", "check_script")]
for c, r in zip(calls, s.call_all(calls)):
    text = r["content"][0]["text"]
    check(c, r["isError"] is True and "outside" not in text and "structuredContent" not in r, text)
text, err, r = s.call("check_script", path="../other/new.ms", text="makestudio 5\n")
check("text outside", err, text)

# ---- several calls, cancel, end
ids = {s.send("tools/call", {"name": "find_commands", "arguments": {"query": "zip"}}) for _ in range(8)}
check("parallel", {s.answer(60)["id"] for _ in range(8)} == ids)
i = s.send("tools/call", {"name": "find_commands", "arguments": {}})
s.raw((json.dumps({"jsonrpc": "2.0", "method": "notifications/cancelled", "params": {"requestId": i}}) + "\n").encode())
time.sleep(2.5)
r = s.request("tools/list")
check("canceled call has no answer", "result" in r, r)
s.send("tools/call", {"name": "find_commands", "arguments": {}})
code, seconds = s.close()
check("end", code == 0 and seconds < 3, (code, seconds))
check("stderr", s.p.stderr.read() == b"")
check("no files left", sorted(glob.glob(root + "/**", recursive=True)) == before)
check("no temporary files", set(glob.glob(os.path.join(tempfile.gettempdir(), "makestudio-mcp-*"))) == temp_before)

# ---- older protocol, folder = current folder
s = Server(option="-mcp", cwd=work)
r = s.request("server/discover", id="probe")
s.modern = False
r = s.request("initialize", {"protocolVersion": "2025-06-18", "capabilities": {},
                             "clientInfo": {"name": "test", "version": "1"}})["result"]
check("initialize", r["protocolVersion"] == "2025-06-18" and r["serverInfo"]["name"] == "makestudio"
      and "resultType" not in r, r)
s.raw(b'{"jsonrpc":"2.0","method":"notifications/initialized"}\n')
r = s.request("ping")
check("ping", r["result"] == {}, r)
r = s.request("tools/list")["result"]
check("old tools/list", len(r["tools"]) == 6 and "resultType" not in r and "ttlMs" not in r, r)
text, err, r = s.call("check_script", path="good.ms")
check("old call", r and r["ok"], text)
check("old end", s.close()[0] == 0)
s = Server(work, other)
s.modern = False
r = s.request("initialize", {"protocolVersion": "1999-01-01"})["result"]
check("unknown old version", r["protocolVersion"] == "2025-11-25", r)
text, err, r = s.call("check_script", path=os.path.join(other, "secret.ms"))
check("second folder", r and r["ok"], text)
s.close()

p = subprocess.run([MS, "/mcp", os.path.join(root, "nothere")], capture_output=True, stdin=subprocess.DEVNULL)
check("folder does not exist", p.returncode == 1 and p.stdout == b"" and p.stderr, p)

if has_link:
    os.rmdir(os.path.join(work, "link"))
shutil.rmtree(root)
print(f"{passed} ok, {failed} failed")
sys.exit(failed > 0)
