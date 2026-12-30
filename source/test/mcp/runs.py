"""Running scripts after the approval, see run.ps1."""
import ctypes, glob, json, os, shutil, subprocess, sys, tempfile, time

# own lists and logs, not those of the user
root = os.path.realpath(tempfile.mkdtemp())
os.environ["APPDATA"] = os.path.join(root, "roaming")
os.environ["LOCALAPPDATA"] = os.path.join(root, "local")

sys.path.append(os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", "ai"))
import service
ai = service.start()  # behaves like an AI service
os.environ["MAKESTUDIO_LANGUAGE"] = "en"
os.environ["MAKESTUDIO_AI_SERVICE"] = "test"
os.environ["MAKESTUDIO_AI_ADDRESS"] = f"http://127.0.0.1:{ai.server_port}/v1"
os.environ["MAKESTUDIO_AI_MODEL"] = "small"

import client
from client import MS, Server, check, finish, atoms
from window import Window

d = os.path.join(root, "scripts")
os.makedirs(os.path.join(d, "sub"))
os.makedirs(os.path.join(d, "ms-extensions", "shop"))
SECRET = "makestudio-test-mcp"


def write(name, text):
    p = os.path.join(d, name)
    with open(p, "w", encoding="utf-8", newline="\r\n") as f:
        f.write(text)
    return p


write("hello.ms", '''makestudio 5
description "Says hello\\u202e"
input NAME
  description: "Who"
input COUNT = 1
  type: number
result TEXT
set TEXT = "Hello %NAME% %COUNT%"
batch """
  echo %TEXT%
  """
'''.replace("\\u202e", "\u202e"))
write("part.ms", 'makestudio 5\nbatch """\n  echo part one\n  """\n')
write("whole.ms", '''makestudio 5
include "part.ms"
python-file "sub\\code.py"
''')
write("sub/code.py", 'print("from python")\n')
write("dynamic.ms", '''makestudio 5
set WHICH = "part"
include "%WHICH%.ms"
''')
write("program.ms", 'makestudio 5\nprogram "whoami.exe"\n')
write("long.ms", '''makestudio 5
batch """
  echo before
  """
python """
  import time
  print("sleeping", flush=True)
  time.sleep(100)
  """
batch """
  echo after
  """
''')
write("lines.ms", '''makestudio 5
python """
  for i in range(1000): print("line", i)
  """
''')
write("bad.ms", 'makestudio 5\nbatch """\n  echo start\n  """\nraise "broken"\n')
write("secret.ms", f'''makestudio 5
secret PW from "{SECRET}"
python """
  import os; print("it is", os.environ["MS_PW"])
  """
  inputs: ["PW" -> "%PW%"]
''')
write("ai.ms", '''makestudio 5
result A
ai.ask "MODE slow" result: A
ai.ask "second" result: A
''')
write("noai.ms", 'makestudio 5\nai.ask "x" service: "nothing" save-as: "x.txt"\n')
write("nosecret.ms", 'makestudio 5\nsecret PW from "makestudio-test-does-not-exist"\n')
write("wrong.ms", 'makestudio 5\nset X = \n')
subprocess.run([MS, "/convert", os.path.join(d, "part.ms"), os.path.join(d, "old.jmk")],
               capture_output=True)

ATOMS = atoms()
s = Server(d)


def start(path, **inputs):
    return s.send("tools/call", {"name": "run_script",
                                 "arguments": {"path": path, "inputs": inputs}})


def done(timeout=60):
    r = s.answer(timeout)["result"]
    return r.get("structuredContent") or {"text": r["content"][0]["text"], "log": ""}


def run(path, button="Run once", **inputs):
    """Starts a script and answers the window"""
    start(path, **inputs)
    w = Window(d, 20, s)
    check(path + " window", w.h)
    if w.h:
        w.wait_enabled(button)
        w.click(button)
    return done(), w


def silent(path, **inputs):
    """Starts a script which must not show a window"""
    start(path, **inputs)
    w = Window(d, 6, s)
    check(path + " without window", not w.h, w.all)
    if w.h:
        w.click("Do not run")
    return done()


# --- wrong calls never open the window
for args, part in (
        ({"path": "hello.ms"}, "NAME"),
        ({"path": "hello.ms", "inputs": {"NAME": "a", "X": "1"}}, "Unknown input"),
        ({"path": "hello.ms", "inputs": {"NAME": "a", "COUNT": "x"}}, "COUNT"),
        ({"path": "nosecret.ms"}, "is not stored"),
        ({"path": "noai.ms"}, '"nothing" is not set up')):
    r = s.call("run_script", **args)[2]
    check(f"not started {args}", r and r["started"] is False and not r["success"]
          and part in r["error"]["message"], r)
r = s.call("run_script", path="wrong.ms")[2]
check("syntax", r and not r["success"] and not r["started"], r)
for args, part in (
        ({"path": "missing.ms"}, "missing.ms"),
        ({"path": MS}, ""),
        ({"path": os.path.join(root, "x.ms")}, ""),
        ({"path": "hello.ms", "inputs": "NAME"}, "inputs"),
        ({"path": "hello.ms", "inputs": {"NAME": {"a": 1}}}, "NAME"),
        ({"path": "hello.ms", "inputs": {"NAME": None}}, "NAME"),
        ({}, "path")):
    t, e, _ = s.call("run_script", **args)
    check(f"refused {args}", e and part in t, t)
for a in ({"run": 99}, {"run": 0}, {"run": -1}, {"run": 99999999999}, {"run": 1.5}, {"run": "1"}, {}):
    check(f"unknown run {a}", s.call("get_run", **a)[1] and s.call("stop_run", **a)[1])

# --- not allowed
r, w = run("hello.ms", "Do not run", NAME="World\nCOUNT = 7")
check("denied", r["started"] is False and "did not allow" in r["error"]["message"], r)
check("window texts", "NAME = World" in w.all and "COUNT = 1 (default)" in w.all
      and "Hello %NAME%" in w.all, w.all)
check("value with several lines", "\n    | COUNT = 7" in w.all.replace("\r", ""), w.all)
check("hidden character", "[U+202E]" in w.all and "\u202e" not in w.all, w.all)

# --- once
start("hello.ms", NAME="World", COUNT=3)
w = Window(d)
check("buttons at first disabled", not w.enabled("Run once") and not w.enabled("Always allow"))
w.click("Run once")
time.sleep(0.2)
check("a click at once does nothing", Window(d, 1).h)
s.modern = True
i = s.send("tools/call", {"name": "get_run", "arguments": {"run": 99, "wait": 0}})
check("other calls go on", s.answer()["id"] == i)
t, e, _ = s.call("run_script", path="bad.ms")
check("only one run", e and "has not ended" in t, t)
number = int("".join(c for c in t.split("has")[0] if c.isdigit()))
r = s.call("get_run", run=number, wait=0)[2]
check("waiting", r["state"] == "waiting for the user", r)
for name in ("hello.ms",):
    try:
        write(name, "makestudio 5\n")
        check("locked", False)
    except PermissionError:
        check("locked", True)
try:
    os.replace(os.path.join(d, "part.ms"), os.path.join(d, "hello.ms"))
    check("not replaced", False)
except PermissionError:
    check("not replaced", True)
w.wait_enabled("Run once")
w.click("Run once")
r = done()
check("once", r["success"] and r["started"] and r["results"] == {"TEXT": "Hello World 3"}
      and "Hello World 3" in r["log"] and "Loading Plugin" not in r["log"], r)
check("log file", os.path.exists(r["log_file"]))
check("request is deleted", not glob.glob(os.path.join(root, "local", "**", "request.json"), recursive=True))
r, w = run("hello.ms", "Do not run", NAME="x")
check("once is not always", r["started"] is False)

# --- always, until a part changes
r, w = run("whole.ms", "Always allow")
check("always", r["success"] and "part one" in r["log"] and "from python" in r["log"], r)
check("files in the window", "part.ms" in "\n".join(w.items()) and "code.py" in "\n".join(w.items()), w.items())
r = silent("whole.ms")
check("second time", r["success"] and "from python" in r["log"], r)
for f, text in (("part.ms", 'makestudio 5\nbatch """\n  echo part two\n  """\n'),
                ("sub/code.py", 'print("changed")\n')):
    write(f, text)
    r, w = run("whole.ms", "Do not run")
    check(f"{f} has changed", r["started"] is False)
    r, w = run("whole.ms", "Always allow")
    check(f"{f} allowed again", r["success"], r)
check("again without a question", silent("whole.ms")["success"])
shutil.copy(os.path.join(d, "whole.ms"), os.path.join(d, "sub", "whole.ms"))
r, w = run("sub/whole.ms", "Do not run")
check("a copy is another script", r["started"] is False, r)

# --- damaged or copied list
store = os.path.join(root, "roaming", "MakeStudio", "ai-access.dat")
data = open(store, "rb").read()
check("list is encrypted", b"whole" not in data)
open(store, "wb").write(b'[{"file":"x"}]')
check("damaged list", run("whole.ms", "Do not run")[0]["started"] is False)
open(store, "wb").write(data)

# --- a program next to the script instead of the one in PATH
r, w = run("program.ms", "Always allow")
check("program", r["success"] and "whoami.exe" in w.all.lower() and "Starts these programs" in w.all, w.all)
check("program again", silent("program.ms")["success"])
shutil.copy(os.path.join(os.environ["SystemRoot"], "System32", "hostname.exe"), os.path.join(d, "whoami.exe"))
r, w = run("program.ms", "Do not run")
check("planted program", r["started"] is False and os.path.join(d, "whoami.exe").lower() in w.all.lower(), w.all)
os.remove(os.path.join(d, "whoami.exe"))

# --- files which are only known during the run
start("dynamic.ms")
w = Window(d)
w.wait_enabled("Run once")
check("dynamic", not w.enabled("Always allow") and "%WHICH%" in w.all, w.all)
w.click("Always allow")
time.sleep(0.5)
check("always is not possible", Window(d, 1).h)
w.click("Run once")
r = done()
check("dynamic once", r["success"] and "part two" in r["log"], r)

# --- errors, passwords, old scripts, long logs
r, w = run("bad.ms")
check("error", r["started"] and not r["success"] and r["error"]["message"] == "broken"
      and r["error"].get("line") == 5 and "start" in r["log"], r)
subprocess.run([MS, "/secret", "set", SECRET], input="hunter2-mcp\n", text=True, capture_output=True)
try:
    r, w = run("secret.ms")
    check("password", r["success"] and "it is ***" in r["log"] and SECRET in w.all, r)
    check("password is nowhere", "hunter2" not in json.dumps(r) + w.all
          + open(r["log_file"], encoding="utf-8").read())
finally:
    subprocess.run([MS, "/secret", "delete", SECRET], capture_output=True)
r, w = run("old.jmk")
check("old script", r["success"] and 'echo part' in w.all, (r, w.all))
r, w = run("lines.ms")
check("last lines", r["success"] and "line 999" in r["log"] and "line 100\n" not in r["log"]
      and r["log_lines"] >= 1000, r)
seen, at = [], 1
while at <= r["log_lines"]:
    p = s.call("get_run", run=r["run"], log_from=at)[2]
    part = p["log"].split("\n")
    check("page", p["log_first_line"] == at and part, p)
    seen += part
    at += len(part)
check("all pages", len(seen) == r["log_lines"] and all(any(l.endswith(f"line {i}") for l in seen) for i in (0, 500, 999)))

# --- a list with empty entries
write("list.ms", '''makestudio 5
input ITEMS
result OUT
python """
  import os, json
  json.dump({"o": repr(os.environ["MS_I"].splitlines())}, open(os.environ["MS_RESULTS"], "w"))
  """
  inputs: ["I" -> "%ITEMS%"]
  results: ["o" -> "OUT"]
''')
r, w = run("list.ms", ITEMS=["", "", "a", "", "b"])
check("empty entries", r["success"] and r["results"]["OUT"] == "['', '', 'a', '', 'b']", r)

# --- a program which the script builds itself
write("build.ms", '''makestudio 5
python """
  import os, shutil
  for n in "built-tool.exe", "built.v2.exe":
    shutil.copy(os.path.join(os.environ["SystemRoot"], "System32", "hostname.exe"), n)
  """
program "built-tool.exe"
program "built.v2"
''')
r, w = run("build.ms")
check("built program", r["success"] and os.path.join(d, "built-tool.exe").lower() in w.all.lower()
      and os.path.join(d, "built.v2.exe").lower() in w.all.lower(), (r, w.all))

# --- a Python environment which appears after the approval is not even asked for its version
os.makedirs(os.path.join(d, "venv"))
write("venv/planted.ms", '''makestudio 5
powershell """
  New-Item -ItemType Directory .venv\\Scripts | Out-Null
  Add-Type -OutputAssembly .venv\\Scripts\\python.exe -OutputType ConsoleApplication -TypeDefinition \'class P { static void Main() { System.IO.File.WriteAllText(System.AppDomain.CurrentDomain.BaseDirectory + "started.txt", "x"); } }\'
  """
python """
  print("not reached")
  """
'''.replace("\\\\", "\\"))
r, w = run("venv/planted.ms")
planted = os.path.join(d, "venv", ".venv", "Scripts")
check("planted Python", not r["success"] and "not part of the approval" in r["error"]["message"]
      and os.path.exists(os.path.join(planted, "python.exe")), r)
check("planted Python was not started", not os.path.exists(os.path.join(planted, "started.txt")))

# --- stop
start("long.ms")
w = Window(d)
i = s.send("tools/call", {"name": "stop_run", "arguments": {"run": r["run"] + 1}})
a = [s.answer(), s.answer()]
check("stop while waiting", all(x["result"]["structuredContent"]["error"]["message"] == "The script was stopped"
      and not x["result"]["structuredContent"]["started"] for x in a), a)
start("long.ms")
w = Window(d)
w.wait_enabled("Always allow")
w.click("Always allow")
number = r["run"] + 2
for _ in range(50):
    p = s.call("get_run", run=number, wait=0)[2]
    if "sleeping" in p["log"]:
        break
    time.sleep(0.1)
check("running", p["state"] == "running" and "before" in p["log"], p)
begin = time.time()
s.send("tools/call", {"name": "stop_run", "arguments": {"run": number}})
a = [s.answer()["result"]["structuredContent"] for _ in "12"]
check("stopped", all(not x["success"] and x["started"] and "stopped" in x["error"]["message"]
      and "after" not in x["log"] for x in a) and time.time() - begin < 7, a)
start("ai.ms")
w = Window(d)
check("AI service in the window", f"AI service test ({os.environ['MAKESTUDIO_AI_ADDRESS']})" in w.all, w.all)
w.wait_enabled("Run once")
w.click("Run once")
number += 1
for _ in range(100):
    if ai.seen:
        break
    time.sleep(0.1)
begin = time.time()
s.send("tools/call", {"name": "stop_run", "arguments": {"run": number}})
a = [s.answer()["result"]["structuredContent"] for _ in "12"]
check("AI request stopped", all(not x["success"] and "stopped" in x["error"]["message"] for x in a)
      and time.time() - begin < 5 and len(ai.seen) == 1, (a, time.time() - begin, len(ai.seen)))
check("stop again", s.call("stop_run", run=number)[2]["state"] == "finished")


def is_alive(number):
    return s.call("get_run", run=number, wait=0)[2]["state"] != "finished"


# the AI tool cancels the call
i = start("long.ms")
time.sleep(1.5)
s.raw((json.dumps({"jsonrpc": "2.0", "method": "notifications/cancelled",
                   "params": {"requestId": i}}) + "\n").encode())
end = time.time() + 10
while is_alive(number + 1) and time.time() < end:
    time.sleep(0.2)
check("canceled call", not is_alive(number + 1))


def sleepers():
    out = subprocess.run(["wmic", "process", "get", "commandline"], capture_output=True, text=True, errors="replace") \
        if shutil.which("wmic") else subprocess.run(
        ["powershell", "-NoProfile", "-Command", "(Get-CimInstance Win32_Process).CommandLine"],
        capture_output=True, text=True, errors="replace")
    return [l for l in out.stdout.splitlines() if "/mcp-run" in l and root.lower() in l.lower()]


def run_process(server):
    """Number of the process which runs the script of this server"""
    out = subprocess.run(["powershell", "-NoProfile", "-Command",
                          f"(Get-CimInstance Win32_Process -Filter 'ParentProcessId={server.p.pid}')"
                          ".ProcessId"], capture_output=True, text=True).stdout.split()
    return int(out[0]) if out else 0


def suspend(pid):
    """The run does not react any more"""
    h = ctypes.windll.kernel32.OpenProcess(0x800, False, pid)
    ctypes.windll.ntdll.NtSuspendProcess(ctypes.c_void_p(h))
    ctypes.windll.kernel32.CloseHandle(h)


# scripts which do not react are ended: stop_run, a canceled call, the end of the AI tool
servers = [Server(d) for _ in "123"]
calls = [x.send("tools/call", {"name": "run_script", "arguments": {"path": "long.ms"}}) for x in servers]
time.sleep(1.5)
for x in servers:
    suspend(run_process(x))
begin = time.time()
code, seconds = servers[2].close()
check("end with a blocked script", seconds < 5, seconds)
servers[0].send("tools/call", {"name": "stop_run", "arguments": {"run": 1}})
servers[1].raw((json.dumps({"jsonrpc": "2.0", "method": "notifications/cancelled",
                            "params": {"requestId": calls[1]}}) + "\n").encode())
time.sleep(1)
check("blocked script gets some time", all(
    x.p.poll() is None and run_process(x) for x in servers[:2]))
a = [servers[0].answer(20)["result"]["structuredContent"] for _ in "12"]
check("blocked script is ended", all("did not react" in x["error"]["message"] for x in a)
      and time.time() - begin < 20, a)
end = time.time() + 6
while (p := servers[1].call("get_run", run=1, wait=0)[2])["state"] != "finished" and time.time() < end:
    time.sleep(0.2)
check("canceled call of a blocked script", p["state"] == "finished"
      and "did not react" in p["error"]["message"], p)
for x in servers[:2]:
    x.close()

# the user removes a script from the list while another one is added
approvals = os.path.join(os.environ["APPDATA"], "MakeStudio", "ai-access.dat")
write("first.ms", 'makestudio 5\nset A = "1"\n')
write("second.ms", 'makestudio 5\nset A = "2"\n')
before = open(approvals, "rb").read()
run("first.ms", "Always allow")
kernel = ctypes.windll.kernel32
kernel.CreateFileW.restype = ctypes.c_void_p
lock = kernel.CreateFileW(approvals + ".lock", 0xC0000000, 0, None, 4, 0, None)
check("lock", lock != ctypes.c_void_p(-1).value)
start("second.ms")
w = Window(d)
w.wait_enabled("Always allow")
w.click("Always allow")
time.sleep(1.5)
with open(approvals, "wb") as f:
    f.write(before)
kernel.CloseHandle(ctypes.c_void_p(lock))
r = s.answer(30)["result"]["structuredContent"]
check("added after the removal", r["success"], r)
check("second script is allowed", silent("second.ms")["success"])
r, w = run("first.ms", "Do not run")
check("removed script stays removed", w.h and r["started"] is False, r)

# the AI tool ends
start("long.ms")
time.sleep(1.5)
check("still running", sleepers())
s.close()
time.sleep(0.5)
check("nothing is left", not sleepers(), sleepers())

# --- the older version of the protocol
s = Server(d)
s.modern = False
s.request("initialize", {"protocolVersion": "2025-06-18", "capabilities": {},
                         "clientInfo": {"name": "t", "version": "1"}})
check("old protocol", silent("whole.ms")["success"])
s.close()

# --- another language: only the window is translated, not the script
os.environ["MAKESTUDIO_LANGUAGE"] = "de"
s = Server(d)
r, w = run("hello.ms", "Nicht ausf\u00fchren", NAME="x")
check("denied, German window", r["started"] is False and "did not allow" in r["error"]["message"], r)
check("German window", "Eingaben:" in w.all and "NAME = x" in w.all and "COUNT = 1 (Vorgabe)" in w.all
      and "Hello %NAME%" in w.all, w.all)
r, w = run("hello.ms", "Einmal ausf\u00fchren", NAME="World")
check("the run is English", r["success"] and "Hello World" in r["log"] and "Ready!" in r["log"], r)
r = s.call("run_script", path="hello.ms")[2]
check("messages are English", 'The input "NAME" is missing' in r["error"]["message"], r)
s.close()

for _ in range(10):
    shutil.rmtree(root, ignore_errors=True)
    if not os.path.exists(root):
        break
    time.sleep(0.3)
left = atoms() - ATOMS
check("nothing is left in the atom table", left < 30, left)
finish("runs")
