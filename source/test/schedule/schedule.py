"""Runs without a user and schedules, see run.ps1.

schedule.py <ms.exe> [run|message|tasks]   the parts can run at the same time

Creates tasks in an own folder of the Task Scheduler and removes them. The runs
started by Windows are noted in the real folder of the user, they are removed too.
"""
import ctypes, ctypes.wintypes, glob, html, http.server, json, os, re, shutil, subprocess, sys, tempfile, threading, time

MS = sys.argv[1]
PART = sys.argv[2] if len(sys.argv) > 2 else ""
GUI = os.path.join(os.path.dirname(MS), "makestudio.exe")
FOLDER = "Make Studio Test %d" % os.getpid()
RUNS = os.path.join(os.environ["LOCALAPPDATA"], "MakeStudio", "runs")
root = os.path.realpath(tempfile.mkdtemp(prefix="ms schedule "))
ok = failed = 0
user32 = ctypes.windll.user32


def check(name, good, info=""):
    global ok, failed
    if good:
        ok += 1
    else:
        failed += 1
        print("FAILED", name, info)


def path(*names):
    return os.path.join(root, *names)


def write(name, text):
    os.makedirs(os.path.dirname(path(name)), exist_ok=True)
    with open(path(name), "w", encoding="utf-8", newline="\n") as f:
        f.write(text)
    return path(name)


def read(name, encoding="utf-8-sig"):
    with open(name, encoding=encoding) as f:
        return f.read()


def ms(*args, timeout=60, **more):
    env = dict(os.environ, MAKESTUDIO_SCHEDULE_FOLDER=FOLDER, **more)
    p = subprocess.run([MS, *args], stdin=subprocess.DEVNULL, stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
                       cwd=root, env=env, timeout=timeout)
    return p.returncode, p.stdout.decode("oem").replace("\r\n", "\n")


def unattended(name, *more):
    code, out = ms(path(name), "/unattended", "/log", path(name + ".log"), "/result", path(name + ".json"), *more)
    r = json.loads(read(path(name + ".json")))
    r["code"], r["out"], r["log"] = code, out, read(path(name + ".log"))
    return r


# --- the start by the Task Scheduler, without it
local = os.path.join(root, "local")
NOTIFICATIONS = os.path.join(root, "notifications.txt")


def launch(script, *args, wait=True):
    # like the task: Delphi does not know \\" as a quote
    line = " ".join('"%s"' % s for s in (GUI, "/scheduled", path(script), *args))
    p = subprocess.Popen(line, cwd=root, env=dict(os.environ, LOCALAPPDATA=local, MAKESTUDIO_NOTIFICATION_FILE=NOTIFICATIONS))
    return p.wait(60) if wait else p


def runs(script):
    stem = os.path.splitext(script)[0]
    return [f for f in sorted(glob.glob(os.path.join(local, "MakeStudio", "runs", "schedule " + stem + " *"))) if os.path.isdir(f)]


def state(folder):
    return json.loads(read(os.path.join(folder, "run.json")))


def message(r):
    return "" if r["success"] else r["error"]["message"]


def windows():
    """Visible windows of consoles, and all of Make Studio"""
    found = set()

    def callback(handle, _):
        if user32.IsWindowVisible(handle):
            name = ctypes.create_unicode_buffer(200)
            user32.GetClassNameW(handle, name, 200)
            title = ctypes.create_unicode_buffer(200)
            user32.GetWindowTextW(handle, title, 200)
            rect = ctypes.wintypes.RECT()
            user32.GetWindowRect(handle, ctypes.byref(rect))
            if rect.right > rect.left and (name.value in ("ConsoleWindowClass", "CASCADIA_HOSTING_WINDOW_CLASS")
                                           or "Make" in title.value):
                # the title of a terminal changes all the time
                found.add((handle, name.value))
        return True

    kind = ctypes.WINFUNCTYPE(ctypes.c_bool, ctypes.wintypes.HWND, ctypes.wintypes.LPARAM)
    user32.EnumWindows(kind(callback), 0)
    return found


def write_popups(popups):
    write("popup.ms", 'makestudio 5\nresult R\nset R = ""\n' + "".join("""try
  pascal \"\"\"
    var V: Variant; T, C: WideString;
    begin
      T := 'Question %d'; C := 'Title';
      V := CreateOleObject('WScript.Shell');
      VarSet('A', IntToStr(V.Popup(T, 0, C, %d)));
    end.
    \"\"\"
except
  set R += "%%A%% %%ErrorMessage%%|"
end
""" % (kind, kind) for kind in popups))


def test_run():
    # --- without a user
    write("message.ms", 'makestudio 5\nresult R\nset R = "a"\ntry\n  message "Größe fehlt"\nexcept\n'
          '  set R = "%ErrorMessage%"\nend\n')
    r = unattended("message.ms")
    check("message is an error", r["code"] == 0 and "Nobody is there" in r["results"]["R"] and "Größe" in r["results"]["R"], r)
    check("log in UTF-8", "Größe fehlt" in r["log"], r["log"])
    write("fails.ms", 'makestudio 5\nmessage "Continue?"\n')
    r = unattended("fails.ms")
    check("not handled", r["code"] == 1 and "Continue?" in message(r) and r["error"]["line"] == 2, r)
    write("box.ms", 'makestudio 5\ninput-box "Name?"\n  result: N\n')
    r = unattended("box.ms")
    check("input box", r["code"] == 1 and "Name?" in message(r), r)

    write("foreign.ms", 'makestudio 5\npascal """\n  begin\n    ShowMessage(\'Hello\');\n  end.\n  """\n')
    start = time.time()
    r = unattended("foreign.ms")
    check("window of a plugin", r["code"] == 1 and "Nobody is there" in message(r) and time.time() - start < 15, r)

    # 0 = ok, 1 = ok and cancel, 2 = abort, retry and ignore, 4 = yes and no, 5 = retry and cancel, 6 = cancel, try
    # again and continue. Expected: cancel, abort or no
    popups = {0: "1", 1: "2", 2: "3", 4: "7", 5: "2", 6: "2"}
    write_popups(popups)
    r = unattended("popup.ms")
    for (kind, answer), text in zip(popups.items(), r["results"].get("R", "").split("|")):
        check("answer %d" % kind, text.startswith(answer + " ") and '"Title": Question %d' % kind in text, text)
    check("all answers", r["results"].get("R", "").count("Nobody") == len(popups), r)

    write("env.ms", 'makestudio 5\nresult R\npowershell "$env:MS_UNATTENDED"\n  result: R\n')
    check("environment variable", unattended("env.ms")["results"]["R"].strip() == "1")
    code, out = ms(path("env.ms"), "/result", path("env.json"))
    check("not without the option", json.loads(read(path("env.json")))["results"]["R"].strip() == "", out)
    code, out = ms(path("env.ms"), "/log", path("missing", "x.log"))
    check("log cannot be written", code == 1, out)

    # --- the start by the Task Scheduler, without it
    write("Größe 1.ms", 'makestudio 5\ninput NAME\nresult R\nset R = "%NAME%"\n')
    code = launch("Größe 1.ms", "NAME=a b ü\\")
    folders = runs("Größe 1.ms")
    check("start", code == 0 and len(folders) == 1 and state(folders[0])["success"] is True, folders)
    check("inputs", json.loads(read(os.path.join(folders[0], "result.json")))["results"]["R"] == "a b ü\\", read(os.path.join(folders[0], "result.json")))
    check("log", "a b ü" in read(os.path.join(folders[0], "log.txt")))
    code = launch("Größe 1.ms")
    check("missing input", code == 1 and "NAME" in state(runs("Größe 1.ms")[-1])["message"])
    check("missing file", launch("missing.ms") == 1 and "missing.ms" in state(runs("missing.ms")[-1])["message"])
    code = launch("Größe 1.ms", "NAME=x", "/approved", "0" * 64)
    check("changed after the approval", code == 1 and "changed" in state(runs("Größe 1.ms")[-1])["message"])

    # old runs: the last one with an error stays
    write("old.ms", "makestudio 5\n")
    launch("old.ms")
    first = runs("old.ms")[0]
    for i in range(205):
        copy = first[:-19] + "20200101-%06d-000" % i
        shutil.copytree(first, copy)
        if i in (0, 1):
            s = state(copy)
            s["success"] = False
            with open(os.path.join(copy, "run.json"), "w") as f:
                json.dump(s, f)
    launch("old.ms")
    left = [os.path.basename(f)[-19:] for f in runs("old.ms")]
    check("old runs", len(left) == 201 and left[0] == "20200101-000001-000", (len(left), left[:3]))

    # ends in the background of the other tests
    write("endless.ms", 'makestudio 5\npowershell "$PID | Set-Content $env:MS_F; Start-Sleep 300"\n  inputs: ["F" -> "%s"]\n'
          % path("pid").replace("\\", "\\\\"))
    endless = launch("endless.ms", "/time-limit", "1", wait=False)


    code = endless.wait(90)
    s = state(runs("endless.ms")[-1])
    check("time limit", code == 1 and not s["success"] and "time limit of 1 minutes" in s["message"], s)
    pid = read(path("pid")).strip()
    out = subprocess.run(["tasklist", "/fi", "PID eq " + pid], capture_output=True).stdout.decode("oem")
    check("its programs are ended", "powershell" not in out.lower(), out)


def test_message():
    def on_error(*args):
        return ms("/schedule", "on-error", *args, LOCALAPPDATA=local)

    def notifications():
        """New ones since the last call"""
        if not os.path.exists(NOTIFICATIONS):
            return []
        lines = read(NOTIFICATIONS).replace("\r\n", "\n").split("</toast>\n")[:-1]
        os.remove(NOTIFICATIONS)
        return lines

    def sent():
        if not os.path.exists(path("sent.txt")):
            return []
        lines = [json.loads(s) for s in read(path("sent.txt")).splitlines()]
        os.remove(path("sent.txt"))
        return lines

    def job(text, name="job.ms"):
        """Runs a script which fails with this text, or not. Returns the report"""
        write("text.txt", text)
        write(name, """makestudio 5
powershell "$t = (Get-Content text.txt -Raw -Encoding UTF8); if ($t) { throw $t }"
""")
        code = launch(name)
        s = state(runs(name)[-1])
        check("result " + text[:20], (code == 0) == (text == "") and s["success"] == (text == ""), s)
        return s.get("report")

    # --- without a script: notification of Windows
    check("no script", "notification of Windows" in on_error()[1])
    check("nothing to report", job("") is None and notifications() == [])
    r = job("Größe <1> & \"x\"")
    n = notifications()
    check("notification", r == {"state": "failed", "success": True} and len(n) == 1 and "Script failed: job.ms" in n[0]
          and "Größe &lt;1&gt; &amp;" in n[0] and 'launch="' + local in n[0] and "log.txt" in n[0], (r, n))
    check("same error", job("Größe <1> & \"x\"") is None and notifications() == [])
    r = job("other")
    n = notifications()
    check("other error", r and r["state"] == "failed" and len(n) == 1 and "other" in n[0], (r, n))
    r = job("")
    n = notifications()
    check("recovered", r == {"state": "recovered", "success": True} and len(n) == 1 and "works again: job.ms" in n[0], (r, n))
    check("only once", job("") is None and notifications() == [])

    # --- the script
    write("notify.ms", """makestudio 5
input TO
input SCRIPT
input STATE
  values: ["failed" "repeated" "recovered"]
input MESSAGE
  type: lines
input LINE
  type: number
input COMMAND
input LOG
  type: file
input COMPUTER
input TIME
powershell \"\"\"
  if (Test-Path broken.txt) { throw 'No server' }
  $v = [ordered]@{}
  foreach ($n in 'TO', 'SCRIPT', 'STATE', 'MESSAGE', 'LINE', 'COMMAND', 'LOG', 'COMPUTER', 'TIME') { $v[$n] = [Environment]::GetEnvironmentVariable("MS_$n") }
  [IO.File]::AppendAllText("$PWD\\sent.txt", ($v | ConvertTo-Json -Compress) + "`n")
  \"\"\"
  inputs: ["TO" -> "%TO%" "SCRIPT" -> "%SCRIPT%" "STATE" -> "%STATE%" "MESSAGE" -> "%MESSAGE%" "LINE" -> "%LINE%"
    "COMMAND" -> "%COMMAND%" "LOG" -> "%LOG%" "COMPUTER" -> "%COMPUTER%" "TIME" -> "%TIME%"]
""".replace("\\\\sent", "\\sent"))
    for args, text in [
        (["none.ms"], "does not exist"),
        (["notify.ms"], "TO"),
        (["notify.ms", "TO=a", "X=1"], '"X"'),
        (["notify.ms", "TO=a", "STATE=failed"], "twice"),
        (["notify.ms", "TO=a", "/repeat", "0m"], "1 minute"),
        (["notify.ms", "TO=a", "every", "1h"], "Parameters"),
        (["notify.ms", "TO=a", "/time-limit", "1h"], "Parameters"),
        (["notify.ms", "TO=a", "/on-error", "notify.ms"], "Parameters"),
        (["off", "TO=a"], "does not exist"),
    ]:
        code, out = on_error(*args)
        check("refused " + " ".join(args), code == 1 and text in out, out)
    check("still none", "notification of Windows" in on_error()[1])
    code, out = on_error("notify.ms", "TO=ü %TEMP% $(x) b")
    check("on-error", code == 0 and "notify.ms" in out and "TO=ü %TEMP% $(x) b" in out and on_error()[1] == out, out)

    text = 'Größe "a b" %TEMP%'
    r = job(text)
    s = sent()
    check("sent", r == {"state": "failed", "success": True} and len(s) == 1 and notifications() == [], (r, s))
    if s:
        s = s[0]
        check("values", s["TO"] == "ü %TEMP% $(x) b" and s["SCRIPT"] == path("job.ms") and s["STATE"] == "failed"
              and text in s["MESSAGE"] and s["LINE"] == "2" and s["COMMAND"] == "powershell"
              and os.path.exists(s["LOG"]) and s["COMPUTER"] == os.environ["COMPUTERNAME"] and s["TIME"][:2] == "20", s)
    check("not again", job(text) is None and sent() == [])
    r = job("")
    s = sent()
    check("works again", r["state"] == "recovered" and len(s) == 1 and s[0]["STATE"] == "recovered" and text in s[0]["MESSAGE"]
          and s[0]["LINE"] == "0", s)

    # several lines, and passwords are not in the message
    write("lines.ms", "makestudio 5\nsecret PW from \"lines-test\"\ntry\n  raise \"%PW%\"\nexcept\n  set M = \"%ErrorMessage%\"\nend\n"
          "raise \"\"\"\n  first\n  second %PW%\n  \"\"\"\n")
    os.environ["MAKESTUDIO_SECRET_LINES_TEST"] = "very-secret-1"
    launch("lines.ms")
    del os.environ["MAKESTUDIO_SECRET_LINES_TEST"]
    s = sent()
    check("several lines", len(s) == 1 and s[0]["MESSAGE"].replace("\r", "").startswith("first\nsecond ***"), s)
    folder = runs("lines.ms")[-1]
    check("no password", not any("very-secret" in read(f) for f in glob.glob(os.path.join(folder, "*"))))

    # the time and the number of all entries do not make another error
    check("time", job("at 12:01:33 no answer")["state"] == "failed" and job("at 9:05 no answer") is None and len(sent()) == 1)
    check("date", job("2026-01-02.csv")["state"] == "failed" and job("2026-01-03.csv")["state"] == "failed" and len(sent()) == 2)
    write("loop.ms", 'makestudio 5\nfor each F in files("in\\*.txt")\n  only-new: "done"\n  keep-going: true\n'
          '  if "%F.name%" = ""\n  end\n  powershell "if ($env:MS_F -match \'bad\') { throw \'damaged\' }"\n    inputs: ["F" -> "%F%"]\nend\n'
          .replace('  if "%F.name%" = ""\n  end\n', ""))
    write("in/a.txt", "")
    write("in/bad1.txt", "")
    launch("loop.ms")
    s = sent()
    check("1 of 2", len(s) == 1 and "1 of 2 entries" in s[0]["MESSAGE"] and "bad1" in s[0]["MESSAGE"], s)
    write("in/b.txt", "")
    write("in/c.txt", "")
    launch("loop.ms")
    check("1 of 3 is the same", "1 of 3 entries" in state(runs("loop.ms")[-1])["message"] and sent() == [])
    write("in/bad2.txt", "")
    launch("loop.ms")
    s = sent()
    check("another file", len(s) == 1 and s[0]["STATE"] == "failed" and "bad2" in s[0]["MESSAGE"], s)

    # --- again after some time
    check("repeat", "again every 1d" in on_error("notify.ms", "TO=a", "/repeat", "1d")[1])
    job("")
    job("E")
    sent()
    check("not yet", job("E") is None)
    report = glob.glob(os.path.join(local, "MakeStudio", "runs", "schedule job *.json"))[0]
    known = json.loads(read(report))
    known["started"] = "%d%s" % (int(known["started"][:4]) - 1, known["started"][4:])
    write(report, json.dumps(known))
    r = job("E")
    s = sent()
    check("repeated", r and r["state"] == "repeated" and len(s) == 1 and s[0]["STATE"] == "repeated", (r, s))
    check("repeated once", job("E") is None and sent() == [])

    # the reminder fails: also a notification, then it is tried again
    known["started"] = "2020" + known["started"][4:]
    write(report, json.dumps(known))
    write("broken.txt", "")
    r = job("E")
    n = notifications()
    check("reminder fails", r and r["state"] == "repeated" and not r["success"] and len(n) == 1 and "No server" in n[0], (r, n))
    r = job("E")
    check("reminder fails again", r and not r["success"] and notifications() == [], r)
    os.remove(path("broken.txt"))
    r = job("E")
    check("reminder sent later", r and r["success"] and len(sent()) == 1 and job("E") is None, r)

    # --- the message itself fails: notification once, then it is tried again
    job("")
    sent()
    write("broken.txt", "")
    r = job("E")
    n = notifications()
    check("message fails", r["state"] == "failed" and not r["success"] and "No server" in r["message"] and len(n) == 1
          and "could not be sent" in n[0] and "No server" in n[0], (r, n))
    r = job("E")
    check("tried again", r["state"] == "failed" and not r["success"] and notifications() == [], r)
    os.remove(path("broken.txt"))
    r = job("E")
    check("then sent", r == {"state": "failed", "success": True} and len(sent()) == 1 and job("E") is None, r)
    write("broken.txt", "")
    r = job("")
    check("recovered fails", r["state"] == "recovered" and not r["success"] and notifications() == [], r)
    os.remove(path("broken.txt"))
    check("recovered later", job("")["success"] and [x["STATE"] for x in sent()] == ["recovered"])
    write(report, "{")
    check("damaged file", job("E")["state"] == "failed" and len(sent()) == 1)

    # --- only the checked text
    write("part.ps1", "")
    write("checked.ms", 'makestudio 5\npowershell-file "part.ps1"\n')
    code, out = on_error("checked.ms", "/only-approved")
    check("only approved", code == 0 and "only approved" in out, out)
    check("approved text", job("F")["success"])
    write("part.ps1", "# other")
    r = job("G")
    check("changed", not r["success"] and "changed after" in r["message"] and len(notifications()) == 1, r)

    # --- another one for this schedule
    job("", "own.ms")
    write("own notify.ms", 'makestudio 5\ninput STATE\npowershell "Add-Content own.txt $env:MS_S"\n  inputs: ["S" -> "%STATE%"]\n')
    write("text.txt", "H")
    launch("own.ms", "/on-error", path("own notify.ms"))
    check("own script", read(path("own.txt")).strip() == "failed", state(runs("own.ms")[-1]))
    os.remove(path("own notify.ms"))
    write("text.txt", "I")
    launch("own.ms", "/on-error", path("own notify.ms"))
    r = state(runs("own.ms")[-1])["report"]
    check("own script is missing", not r["success"] and "own notify.ms" in r["message"], r)
    check("off", "notification of Windows" in on_error("off")[1] and "notification of Windows" in on_error()[1])

    # --- /inputs
    write("in.ms", 'makestudio 5\ninput A\ninput B = 1\nresult R\nset R = "%A%|%B%"\n')
    for text, expected in [('{"A": "x \\"y\\"\\nü", "B": 5}', 'x "y"\nü|5'), ('{"A": "a", "a": "b"}', "twice"), ('{"A": ["a"]}', "not possible"),
                           ('{"A": null}', "not possible"), ('["A"]', "JSON object"), ("{", "JSON object"), ('{"X": "a"}', "X")]:
        write("in.json", text)
        code, out = ms(path("in.ms"), "/inputs", path("in.json"), "/result", path("out.json"))
        r = json.loads(read(path("out.json")))
        got = r["results"]["R"].replace("\r", "") if r["success"] else r["error"]["message"]
        check("inputs " + text, got == expected if code == 0 else expected in got, (code, got))
    code, out = ms(path("in.ms"), "/inputs", path("missing.json"), "/result", path("out.json"))
    check("inputs missing", code == 1 and "missing.json" in json.loads(read(path("out.json")))["error"]["message"], out)

    # --- the example for a chat
    received = []

    class Server(http.server.BaseHTTPRequestHandler):
        def do_POST(self):
            received.append(json.loads(self.rfile.read(int(self.headers["Content-Length"]))))
            self.send_response(200)
            self.send_header("Content-Length", "0")
            self.end_headers()

        def log_message(self, *args):
            pass

    server = http.server.HTTPServer(("127.0.0.1", 0), Server)
    threading.Thread(target=server.serve_forever, daemon=True).start()
    chat = os.path.join(os.path.dirname(__file__), "..", "..", "examples", "schedule", "chat.ms")
    address = "http://127.0.0.1:%d/hook-secret" % server.server_port
    code, out = ms(chat, "MESSAGE=Größe", MAKESTUDIO_SECRET_ERROR_CHAT=address)
    check("chat", code == 0 and len(received) == 1 and "Größe" in received[0]["text"] and "test.ms" in received[0]["text"]
          and "hook-secret" not in out, (out, received))
    code, out = ms(chat, "MESSAGE=Größe", "FORMAT=card", MAKESTUDIO_SECRET_ERROR_CHAT=address)
    check("card", code == 0 and len(received) == 2 and received[1]["attachments"][0]["content"]["body"][1]["text"] == "Größe", (out, received))
    server.shutdown()


def test_tasks():
    # --- tasks
    try:
        code, out = ms("/schedule", "list")
        check("none", code == 0 and "no schedules" in out, out)
        code, out = ms("/schedule")
        check("help", code == 1 and "/schedule add" in out, out)

        write("job.ms", 'makestudio 5\ninput FILE\n  type: file\ninput FLAG = false\n  type: bool\nresult R\n'
              'powershell "Start-Sleep 3; (Get-Location).Path"\n  result: R\nset R += "%FILE%"\nset R += "%FLAG%"\n')
        bad = [
            (["job.ms"], "When?"),
            (["job.ms", "every", "5x"], "5x"),
            (["job.ms", "every", "0m"], "1 minute"),
            (["job.ms", "every", "31d"], "30 days"),
            (["job.ms", "every", "1d", "at", "25:00"], "25:00"),
            (["job.ms", "weekly", "mon"], "When?"),
            (["job.ms", "weekly", "mon,xyz", "at", "6:00"], "When?"),
            (["job.ms", "every", "1h"], "FILE"),
            (["job.ms", "every", "1h", "FILE=a", "X=1"], '"X"'),
            (["job.ms", "every", "1h", "FILE=a", "file=b"], "twice"),
            (["job.ms", "every", "1h", "FILE=a", "FLAG=maybe"], "maybe"),
            (["job.ms", "every", "1h", "FILE=%TEMP%"], "cannot be used"),
            (["job.ms", "every", "1h", "FILE=$(Arg0)"], "cannot be used"),
            (["job.ms", "every", "1h", "FILE=a", "/time-limit", "0m"], "time limit"),
            (["job.ms", "every", "1h", "FILE=a", "/other"], "Parameters"),
            (["none.ms", "every", "1h"], "does not exist"),
        ]
        for args, text in bad:
            code, out = ms("/schedule", "add", *args)
            check("refused " + " ".join(args), code == 1 and text in out, out)
        write("secret.ms", 'makestudio 5\nsecret PW from "schedule-test-missing"\n')
        code, out = ms("/schedule", "add", "secret.ms", "every", "1h", "PW=abc")
        check("password as an input", code == 1 and "is a password" in out and "abc" not in out, out)
        code, out = ms("/schedule", "add", "secret.ms", "every", "1h")
        check("password missing", code == 1 and "not stored" in out, out)
        check("nothing was added", "no schedules" in ms("/schedule", "list")[1])

        code, out = ms("/schedule", "add", "job.ms", "every", "15m", "FILE=data ü\\a.csv", "FLAG=TRUE", "/time-limit", "30m")
        check("add", code == 0 and out.startswith("Added: ") and "every 15m" in out and "time limit 30m" in out
              and "FILE=" + path("data ü", "a.csv") in out and "not started yet" in out, out)
        for args, text in [
            (["every", "1h", "at", "06:00"], "every 1h at 06:00"),
            (["every", "1440m", "at", "6:00"], "every 1d at 06:00"),
            (["weekly", "sun,fri,mon", "at", "23:59"], "weekly mon,fri,sun at 23:59"),
            (["every", "2d", "at", "00:00"], "every 2d at 00:00"),
        ]:
            code, out = ms("/schedule", "add", "job.ms", *args, "FILE=a b.csv", "FLAG=true")
            next_start = re.search(r"next start (\d{4}-\d\d-\d\d \d\d:\d\d)", out)
            check("changed " + text, code == 0 and out.startswith("Changed: ") and text in out and next_start
                  and next_start[1] >= time.strftime("%Y-%m-%d %H:%M"), out)
        code, out = ms("/schedule", "list")
        check("only one", out.count("job.ms") == 1, out)

        # the task of another user for the same script has another name
        def other(command):
            script = ("$s = New-Object -ComObject Schedule.Service; $s.Connect(); $f = $s.GetFolder('\\%s'); " % FOLDER) + command
            p = subprocess.run(["powershell", "-NoProfile", "-Command", script], stdin=subprocess.DEVNULL, capture_output=True)
            return p.stdout.decode("oem").strip()

        other("$t = $f.GetTasks(1).Item(1); $x = $t.Xml -replace 'PT30M|PT\\d+M', 'PT99M'; "
              "$null = $f.RegisterTask('a other', $x, 6, $null, $null, 3); $f.GetTask('a other').Enabled = $false")
        before = other("$f.GetTask('a other').Xml")
        out = ms("/schedule", "list")[1]
        check("not in the list", before and out.count("job.ms") == 1 and "switched off" not in out, out)
        ms("/schedule", "add", "job.ms", "every", "3h", "FILE=a b.csv", "FLAG=true")
        ms("/schedule", "remove", "job.ms")
        check("not changed", other("$f.GetTask('a other').Xml") == before)
        check("only this one is left", "no schedules" in ms("/schedule", "list")[1])
        other("$f.DeleteTask('a other', 0)")
        ms("/schedule", "add", "job.ms", "every", "3h", "FILE=a b.csv", "FLAG=true")

        # changed in the Task Scheduler to something which cannot be written
        old = other("$f.GetTasks(1).Item(1).Xml")
        for has_duration in (True, False):
            other("$t = $f.GetTasks(1).Item(1); $d = $t.Definition; "
                  + ("$d.Triggers.Item(1).Repetition.Duration = 'PT8H'; " if has_duration else "$d.Triggers.Item(1).EndBoundary = '2040-01-01T00:00:00'; ")
                  + "$null = $f.RegisterTaskDefinition($t.Name, $d, 6, $null, $null, 3)")
            changed = other("$f.GetTasks(1).Item(1).Xml") != old
            out = ms("/schedule", "list")[1]
            check("other times", changed and "as set in the Task Scheduler" in out, out)
            ms("/schedule", "add", "job.ms", "every", "3h", "FILE=a b.csv", "FLAG=true")
            check("times are replaced", "every 3h" in ms("/schedule", "list")[1])

        # Windows starts it, no window may appear
        before = windows()
        code, out = ms("/schedule", "run", "job.ms")
        check("run", code == 0, out)
        seen, running, end = set(), False, time.time() + 40
        while time.time() < end:
            seen |= windows() - before
            code, out = ms("/schedule", "list")
            running |= "running since" in out
            if "last run" in out:
                break
        check("finished", ": successful" in out and running, out)
        check("no window", not seen, seen)
        log = re.search(r"^  (\S.*log\.txt)$", out, re.M)
        result = json.loads(read(os.path.join(os.path.dirname(log[1]), "result.json")))["results"]["R"] if log else ""
        check("folder and inputs", root in result and path("a b.csv") in result and "true" in result.lower(), result)

        # only the approved text
        write("part.ms", 'makestudio 5\nset A = "1"\n')
        write("main.ms", 'makestudio 5\nrun "part.ms"\n')
        write("report.ms", 'makestudio 5\ninput STATE\ninput MESSAGE\npowershell "Add-Content report.txt $env:MS_S"\n  inputs: ["S" -> "%STATE%"]\n')
        for args, text in [(["/repeat", "1d"], "together with"), (["/on-error", "none.ms"], "does not exist"),
                           (["/on-error", "report.ms", "/repeat", "0m"], "1 minute"), (["/on-error", "job.ms"], "FILE")]:
            code, out = ms("/schedule", "add", "main.ms", "every", "1h", *args)
            check("refused " + " ".join(args), code == 1 and text in out, out)
        code, out = ms("/schedule", "add", "main.ms", "every", "1h", "/only-approved", "/on-error", "report.ms", "/repeat", "1d")
        check("only approved", code == 0 and ", only approved" in out
              and "after an error: " + path("report.ms") + ", again every 1d, only approved" in out, out)

        def run_main():
            done = ms("/schedule", "list")[1]
            ms("/schedule", "run", "main.ms")
            for _ in range(60):
                time.sleep(0.3)
                out = ms("/schedule", "list")[1]
                out = out[out.index("main.ms"):]
                if "last run" in out and out.split("log.txt")[0] not in done:
                    return out
            return out

        out = run_main()
        check("approved text runs", ": successful" in out, out)
        write("part.ms", 'makestudio 5\nset A = "2"\n')
        out = run_main()
        check("change of a part", "changed after" in out, out)
        for _ in range(40):
            out = ms("/schedule", "list")[1]
            if "was sent" in out:
                break
            time.sleep(0.3)
        check("message", 'message "failed" was sent' in out and read(path("report.txt")).strip() == "failed", out)
        reports = glob.glob(os.path.join(RUNS, "schedule main *.json"))
        reports = [f for f in reports if json.loads(read(f))["script"].lower() == path("main.ms").lower()]
        check("noted", len(reports) == 1, reports)
        write("open.ms", 'makestudio 5\nset F = "part.ms"\nrun "%F%"\n')
        code, out = ms("/schedule", "add", "open.ms", "every", "1h", "/only-approved")
        check("unknown files", code == 1 and "only known during the run" in out, out)

        os.remove(path("main.ms"))
        check("file is gone", "does not exist any more" in ms("/schedule", "list")[1])
        code, out = ms("/schedule", "remove", "main.ms")
        check("remove", code == 0 and "main.ms" not in ms("/schedule", "list")[1], out)
        check("forgotten", not any(os.path.exists(f) for f in reports))
        code, out = ms("/schedule", "remove", "main.ms")
        check("remove again", code == 1 and "no schedule" in out, out)
        check("run without a schedule", ms("/schedule", "run", "main.ms")[0] == 1)
        ms("/schedule", "remove", "job.ms")
        check("all removed", "no schedules" in ms("/schedule", "list")[1])
        query = subprocess.run(["schtasks", "/query", "/tn", "\\" + FOLDER + "\\"], capture_output=True)
        check("folder removed", query.returncode != 0)
    finally:
        subprocess.run(["powershell", "-NoProfile", "-Command", """
            $s = New-Object -ComObject Schedule.Service; $s.Connect()
            try { $f = $s.GetFolder('\\%s') } catch { exit }
            foreach ($t in $f.GetTasks(1)) { $t.Stop(0); $f.DeleteTask($t.Name, 0) }
            $s.GetFolder('\\').DeleteFolder('%s', 0)""" % (FOLDER, FOLDER)], stdin=subprocess.DEVNULL)
        for folder in glob.glob(os.path.join(RUNS, "schedule *")):
            try:
                if json.loads(read(os.path.join(folder, "run.json")))["script"].lower().startswith(root.lower()):
                    shutil.rmtree(folder)
            except (OSError, ValueError, KeyError):
                pass


for name, test in ("run", test_run), ("message", test_message), ("tasks", test_tasks):
    if PART in ("", name):
        test()
shutil.rmtree(root, ignore_errors=True)
print(f"schedule {PART}: {ok} ok, {failed} failed")
sys.exit(failed > 0)
