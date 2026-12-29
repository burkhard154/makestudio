"""Scripts which the user offers as tools of their own, see run.ps1."""
import ctypes, json, os, shutil, tempfile, time
from ctypes import wintypes

# own lists and logs, not those of the user
root = os.path.realpath(tempfile.mkdtemp())
os.environ["APPDATA"] = os.path.join(root, "roaming")
os.environ["LOCALAPPDATA"] = os.path.join(root, "local")
# the names of the buttons, whatever the language of Windows is
os.environ["MAKESTUDIO_LANGUAGE"] = "en"

from client import META, Server, check, finish, atoms
from window import Window

d = os.path.join(root, "scripts")
other = os.path.join(root, "other")
os.makedirs(d)
os.makedirs(other)
store = os.path.join(root, "roaming", "MakeStudio", "ai-access.dat")
BUILTIN = 9


def write(name, text, folder=d):
    p = os.path.join(folder, name)
    with open(p, "w", encoding="utf-8", newline="\r\n") as f:
        f.write(text)
    return p


class Blob(ctypes.Structure):
    _fields_ = [("size", wintypes.DWORD), ("data", ctypes.POINTER(ctypes.c_char))]


def crypt(data, protect):
    source, target = Blob(len(data), ctypes.create_string_buffer(data, len(data))), Blob()
    f = ctypes.windll.crypt32.CryptProtectData if protect else ctypes.windll.crypt32.CryptUnprotectData
    assert f(ctypes.byref(source), None, None, None, None, 1, ctypes.byref(target))
    return ctypes.string_at(target.data, target.size)


def entries():
    return json.loads(crypt(open(store, "rb").read(), False))


def offer(**tools):
    """What the check box in Extra / AI access... does: file without extension = tool"""
    data = entries()
    for e in data:
        name = os.path.splitext(os.path.basename(e["file"]))[0]
        if name in tools:
            e.pop("tool", None)
            if tools[name]:
                e["tool"] = tools[name]
    with open(store + ".test", "wb") as f:
        f.write(crypt(json.dumps(data).encode(), True))
    os.replace(store + ".test", store)


def tools(server):
    r = server.request("tools/list")["result"]
    return {t["name"]: t for t in r["tools"][BUILTIN:]}, r


def allow(server, path, button="Always allow", inputs=None, folder=d):
    server.send("tools/call", {"name": "run_script", "arguments": {"path": path, "inputs": inputs or {}}})
    w = Window(folder, 20, server)
    check(path + " window", w.h)
    if w.h:
        w.wait_enabled(button)
        w.click(button)
    return server.answer(60)["result"]["structuredContent"]


build = '''makestudio 5
description "Builds the setup"
input VERSION
  description: "Version of the setup"
input COUNT = 3
  type: number
input SIZE = 2
  type: number
  values: ["1" "2"]
input SIGN = false
  type: bool
input KIND = "beta"
  values: ["beta" "release"]
input TARGET = "out"
  type: folder
  description: "Output"
input NOTES
  type: lines
input WHERE = "%WindowsFolder%"
input ONLY = true
  type: bool
  values: ["true"]
input LIST = "x"
  type: lines
  values: ["x" "y"]
result TEXT
  description: "What was built"
set TEXT = "%VERSION% %COUNT% %SIGN% %KIND% %NOTES%"
'''
write("Build Setup.ms", build)
write("simple.ms", 'makestudio 5\nset A = "1"\n')
write("accent.ms", 'makestudio 5\ninput GR\u00d6SSE = "1"\nset A = "1"\n')
write("far.ms", 'makestudio 5\nset A = "1"\n', other)

ATOMS = atoms()
s = Server(d, other)
check("allowed", allow(s, "Build Setup.ms", inputs={"VERSION": "1", "NOTES": "x"})["success"])
check("allowed", allow(s, "simple.ms")["success"])
check("allowed", allow(s, "accent.ms")["success"])
check("allowed", allow(s, os.path.join(other, "far.ms"), folder=other)["success"])
check("nothing is offered at first", tools(s)[0] == {})
s.close()

# --- list
s = Server(d)
offer(**{"Build Setup": "build_setup", "simple": "run_script", "far": "far", "accent": "accent"})
t, r = tools(s)
check("only suitable scripts below the folder", list(t) == ["build_setup"], list(t))
check("not for everybody", r["cacheScope"] == "private" and 0 < r["ttlMs"] <= 60000, r["ttlMs"])
b = t.get("build_setup", {"description": "", "inputSchema": {"properties": {}}})
check("description", b["description"].startswith("Builds the setup\n") and '"Build Setup.ms"' in b["description"]
      and "Results: TEXT (What was built)" in b["description"], b)
check("title and hints", b["title"] == "Build Setup" and b["annotations"]["readOnlyHint"] is False
      and b["annotations"]["destructiveHint"] is True, b)
p = b["inputSchema"]["properties"]
check("required", b["inputSchema"]["required"] == ["VERSION", "NOTES"]
      and b["inputSchema"]["additionalProperties"] is False, b)
check("text", p["VERSION"] == {"type": "string", "description": "Version of the setup"}, p)
check("number", p["COUNT"]["type"] == "integer" and p["COUNT"]["default"] == 3, p)
check("numbers", p["SIZE"]["enum"] == [1, 2] and p["SIZE"]["default"] == 2, p)
check("bool", p["SIGN"]["type"] == "boolean" and p["SIGN"]["default"] is False, p)
check("values", p["KIND"]["enum"] == ["beta", "release"] and p["KIND"]["default"] == "beta", p)
check("folder", p["TARGET"]["type"] == "string" and p["TARGET"]["default"] == "out"
      and "folder" in p["TARGET"]["description"], p)
check("lines", p["NOTES"]["type"] == "array" and p["NOTES"]["items"] == {"type": "string"}, p)
check("bool with values", p["ONLY"]["enum"] == [True] and p["ONLY"]["default"] is True, p)
check("lines with values", p["LIST"]["type"] == "string" and p["LIST"]["enum"] == ["x", "y"]
      and p["LIST"]["default"] == "x" and "items" not in p["LIST"], p)
check("variable is no default", "default" not in p["WHERE"], p)
offer(simple="simple")
check("order", list(tools(s)[0]) == ["build_setup", "simple"])

# --- call
r = s.call("build_setup", VERSION="1.2", COUNT=5, ONLY=True, LIST="y", SIGN=True, KIND="release", NOTES=["a", "b"])[2]
check("call", r["success"] and r["results"]["TEXT"].replace("\r\n", "\n").lower() == "1.2 5 true release a\nb", r)
check("get_run", s.call("get_run", run=r["run"])[2]["state"] == "finished")
for args, part in (({"NOTES": []}, "VERSION"), ({"VERSION": "1", "NOTES": [], "X": 1}, "X"),
                   ({"VERSION": "1", "NOTES": [], "COUNT": "many"}, "COUNT"),
                   ({"VERSION": "1", "NOTES": [], "KIND": "gamma"}, "KIND")):
    r = s.call("build_setup", **args)[2]
    check(f"refused {args}", not r["success"] and r["started"] is False and part in r["error"]["message"], r)
for name in ("far", "missing", "BUILD_SETUP", "list_script_tools", ""):
    r = s.request("tools/call", {"name": name, "arguments": {}})
    check("unknown " + name, r.get("error", {}).get("code") == -32602, r)
r = s.request("tools/call", {"name": "simple", "arguments": [1]})
check("wrong arguments", r["error"]["code"] == -32602, r)

# --- a changed script
write("Build Setup.ms", build.replace("Builds the", "Creates the"))
check("changed script is no tool", list(tools(s)[0]) == ["simple"])
s.send("tools/call", {"name": "build_setup", "arguments": {"VERSION": "1", "NOTES": []}})
w = Window(d, 20, s)
check("asks again", w.h and "Creates the" in w.all, w.all)
w.wait_enabled("Do not run")
w.click("Do not run")
check("not started", s.answer(30)["result"]["structuredContent"]["started"] is False)
allow(s, "Build Setup.ms", inputs={"VERSION": "1", "NOTES": "x"})
t = tools(s)[0]
check("tool again after the approval", "build_setup" in t and t["build_setup"]["description"].startswith("Creates"), t)
s.close()

# --- messages about changes
s = Server(d)
s.send("subscriptions/listen", {"notifications": {"toolsListChanged": True, "promptsListChanged": True}})
i = s.id
r = s.answer()
check("acknowledged", r["method"] == "notifications/subscriptions/acknowledged" and r["params"] == {
    "notifications": {"toolsListChanged": True}, "_meta": {"io.modelcontextprotocol/subscriptionId": i}}, r)
s.send("subscriptions/listen", {"notifications": {}})
check("nothing wanted", s.answer()["params"]["notifications"] == {})
check("wrong subscription", s.request("subscriptions/listen", {})["error"]["code"] == -32602)
time.sleep(0.3)
offer(simple=None)
r = s.answer(10)
check("changed", r["method"] == "notifications/tools/list_changed"
      and r["params"]["_meta"] == {"io.modelcontextprotocol/subscriptionId": i}, r)
check("list after the change", list(tools(s)[0]) == ["build_setup"])
offer(far="far2")
time.sleep(2.5)
check("a script of another folder is no change", s.q.empty())
s.raw((json.dumps({"jsonrpc": "2.0", "method": "notifications/cancelled", "params": {"requestId": i}}) + "\n").encode())
time.sleep(0.2)
offer(simple="simple")
time.sleep(2.5)
check("canceled", s.q.empty())
s.p.stdin.close()
r = s.answer(10)
check("end of the subscription", r["id"] == i + 1 and r["result"]["resultType"] == "complete"
      and r["result"]["_meta"]["io.modelcontextprotocol/subscriptionId"] == i + 1, r)
check("end", s.p.wait(10) == 0)

s = Server(d)
s.modern = False
r = s.request("initialize", {"protocolVersion": "2025-11-25", "capabilities": {}, "clientInfo": {"name": "t", "version": "1"}})
check("capability", r["result"]["capabilities"]["tools"] == {"listChanged": True}, r)
check("old list", set(tools(s)[0]) == {"build_setup", "simple"})
offer(simple=None)
r = s.answer(10)
check("old message", r == {"jsonrpc": "2.0", "method": "notifications/tools/list_changed"}, r)
r = s.call("build_setup", VERSION="2", NOTES=["n"])[2]
check("old call", r["success"], r)
os.remove(store)
check("empty list", s.answer(10)["method"] == "notifications/tools/list_changed" and tools(s)[0] == {})
s.close()

for _ in range(10):
    shutil.rmtree(root, ignore_errors=True)
    if not os.path.exists(root):
        break
    time.sleep(0.3)
left = atoms() - ATOMS
check("nothing is left in the atom table", left < 30, left)
finish("scripts")
