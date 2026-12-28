"""for each with only-new and keep-going, see run.ps1."""
import json, os, shutil, subprocess, sys, tempfile, time

MS = sys.argv[1]
root = os.path.realpath(tempfile.mkdtemp())
ok = failed = 0


def check(name, good, info=""):
    global ok, failed
    if good:
        ok += 1
    else:
        failed += 1
        print("FAILED", name, info)


def path(*names):
    return os.path.join(root, *names)


def read(name):
    with open(path(name), encoding="utf-8") as f:
        return f.read()


def write(name, text, age=None):
    os.makedirs(os.path.dirname(path(name)), exist_ok=True)
    with open(path(name), "w", encoding="utf-8", newline="\n") as f:
        f.write(text)
    if age is not None:
        os.utime(path(name), (time.time() - age,) * 2)


def start(script):
    return subprocess.Popen([MS, path(script), "/result", path(script + ".json")],
                            stdin=subprocess.DEVNULL, stdout=subprocess.PIPE, stderr=subprocess.STDOUT)


def run(script):
    p = start(script)
    out = p.communicate(timeout=60)[0].decode("oem")
    with open(path(script + ".json"), encoding="utf-8-sig") as f:
        r = json.load(f)
    r["out"] = out
    r["code"] = p.returncode
    return r


def seen(r):
    """Processed entries, or the message of the error"""
    return r["results"].get("SEEN", "").replace(root + "\\", "") if r["success"] else r["error"]["message"]


def loop(name, head, options, body="", after=""):
    write(name, 'makestudio 5\nresult SEEN\nset SEEN = ""\n' + head + "".join("\n  " + o for o in options)
          + '\n  set SEEN += "%E%;"\n' + body + "end\n" + after)


# --- files
for n in "abc":
    write(f"in\\{n}.csv", n, 1000)
loop("files.ms", 'for each E in files("in\\*.csv")', ['only-new: "done\\Größe.done"'])
r = run("files.ms")
check("missing folder of the file", r["code"] == 1 and "cannot be opened" in seen(r), seen(r))
os.makedirs(path("done"))
r = run("files.ms")
check("all new", seen(r) == "in\\a.csv;in\\b.csv;in\\c.csv;", r)
r = run("files.ms")
check("nothing new", seen(r) == "" and "0 of 3 entries are new" in r["out"], r)
write("in\\b.csv", "changed", 900)
write("in\\d.csv", "d", 900)
check("changed and added", seen(run("files.ms")) == "in\\b.csv;in\\d.csv;")
write("in\\a.csv", "x", 800)
check("same size, other time", seen(run("files.ms")) == "in\\a.csv;")
os.rename(path("in", "a.csv"), path("in", "A.CSV"))
check("upper case is no change", seen(run("files.ms")) == "")
lines = read("done\\Größe.done").splitlines()
check("one line per event", len(lines) == 7 and all(json.loads(line) for line in lines), lines)

# the project is moved, the list next to the files keeps its paths
loop("move\\s.ms", 'for each E in files("in\\*.csv")', ['only-new: "x.done"'])
write("move\\in\\ä.csv", "1", 1000)
check("before moving", "ä.csv" in seen(run("move\\s.ms")))
os.rename(path("move"), path("moved"))
check("after moving", seen(run("moved\\s.ms")) == "")

# --- errors
fail = '  if E contains "b"\n    raise "broken %E%" code: 7\n  end\n'
loop("error.ms", 'for each E in ["a" "b" "c" "b2"]', ['only-new: "error.done"'], fail)
r = run("error.ms")
check("stops at the error", r["code"] == 1 and seen(r) == "broken b" and r["error"]["code"] == 7, r)
loop("error.ms", 'for each E in ["a" "b" "c" "b2"]', ['only-new: "error.done"', "keep-going: true"], fail)
r = run("error.ms")
check("continues", seen(r).split() == "2 of 3 entries failed: b: broken b b2: broken b2".split(), r)
check("only those with an error again", seen(run("error.ms")).startswith("2 of 2 entries failed"))
loop("error.ms", 'for each E in ["a" "b" "c" "b2"]', ['only-new: "error.done"', "keep-going: true"])
check("repaired", seen(run("error.ms")) == "b;b2;")

handled = '  try\n    raise "x"\n  except\n%s  end\n'
loop("handled.ms", 'for each E in ["1"]', ['only-new: "h.done"'], handled % "    raise\n")
check("raise again", seen(run("handled.ms")) == "x")
loop("handled.ms", 'for each E in ["1"]', ['only-new: "h.done"'], handled % '    set A = "1"\n')
check("still new", seen(run("handled.ms")) == "1;")
check("handled is processed", seen(run("handled.ms")) == "")

# --- keep-going and try
write("try.ms", '''makestudio 5
result SEEN
set SEEN = ""
try
  for each E in ["1" "2"]
    keep-going: true
    try
      raise "x%E%"
    finally
      set SEEN += "f%E%;"
    end
  end
except
  set SEEN += "%ErrorMessage%;"
end
for each E in ["3"]
  set SEEN += "%E%"
end
''')
r = seen(run("try.ms"))
check("try inside and outside", r.split() == "f1;f2;2 of 2 entries failed: 1: x1 2: x2;3".split(), r)
write("nested.ms", '''makestudio 5
result SEEN
set SEEN = ""
for each A in ["1" "2"]
  keep-going: true
  for each B in ["x" "y"]
    only-new: "nested.done"
    if A = 1
      raise "e%A%%B%"
    end
    set SEEN += "%A%%B%;"
  end
end
''')
r = run("nested.ms")
check("inner loop is left", seen(r).split() == "1 of 2 entries failed: 1: e1x".split(), seen(r))
check("inner loop began again", "2x;2y;" in r["out"], r["out"][-600:])
write("many.ms", '''makestudio 5
set L = ""
for N = 1 to 14
  set L += ["n%N%"]
end
for each E in L
  keep-going: true
  raise "no"
end
''')
r = run("many.ms")
check("many errors", seen(r).startswith("14 of 14") and seen(r).endswith("... and 4 more"), r)
write("last.ms", 'makestudio 5\nresult SEEN\nfor each E in []\n  keep-going: true\nend\nset SEEN = "x"\n')
check("empty list", seen(run("last.ms")) == "x")
write("outside.ms", 'makestudio 5\nfor each E in ["1"]\n  keep-going: true\nend\nraise "after"\n')
check("error behind the loop", seen(run("outside.ms")) == "after")

# --- lists, folders, JSON
loop("list.ms", 'for each E in ["a" "A" " b " "" "ä"]', ['only-new: "list.done"'])
r = run("list.ms")
check("list", seen(r) == "a;A; b ;;ä;", r)
check("list again", seen(run("list.ms")) == "", read("list.done"))
loop("twice.ms", 'for each E in ["a" "a" "b"]', ['only-new: "twice.done"'])
check("entry twice", seen(run("twice.ms")) == "a;b;")
os.makedirs(path("dirs", "one"))
loop("folders.ms", 'for each E in folders("dirs\\*")', ['only-new: "f.done"'])
check("folders", seen(run("folders.ms")) == "dirs\\one;")
write("dirs\\one\\new.txt", "")
os.makedirs(path("dirs", "two"))
check("a folder is only recognized by its name", seen(run("folders.ms")) == "dirs\\two;")


def jsonloop(entries, *options):
    write("json.ms", 'makestudio 5\nresult SEEN\nset SEEN = ""\nset L = """\n  ' + json.dumps(entries)
          + '\n  """\nfor each E in L\n' + "".join(f"  {o}\n" for o in options) + '  set SEEN += "%E.id%;"\nend\n')
    return seen(run("json.ms"))


check("json", jsonloop([{"id": 1, "v": 1}, {"id": 2, "v": 1}], 'only-new: "j.done"') == "1;2;")
check("json changed", jsonloop([{"id": 1, "v": 2}, {"id": 2, "v": 1}], 'only-new: "j.done"') == "1;")
check("key", jsonloop([{"id": 1, "v": 1}, {"id": 2, "v": 1}], 'only-new: "k.done"', 'key: "id"') == "1;2;")
check("key again", jsonloop([{"id": 1, "v": 5}, {"id": 3}], 'only-new: "k.done"', 'key: "id"') == "3;")
check("key missing", 'no value "nr"' in jsonloop([{"id": 1}], 'only-new: "k.done"', 'key: "nr"'))
o = ('only-new: "m.done"', 'key: "id"', "forget-missing: true")
check("alarm", jsonloop([{"id": 1}, {"id": 2}], *o) == "1;2;")
check("alarm goes on", jsonloop([{"id": 1}, {"id": 2}], *o) == "")
check("alarm ends", jsonloop([{"id": 2}], *o) == "")
check("alarm again", jsonloop([{"id": 1}, {"id": 2}], *o) == "1;")
check("nothing left", jsonloop([], *o) == "" and jsonloop([{"id": 1}, {"id": 2}], *o) == "1;2;")

# --- files which are being written
write("w\\old.txt", "1", 1000)
write("w\\young.txt", "1", 5)
write("w\\future.txt", "1", -20)
loop("age.ms", 'for each E in files("w\\*.txt")', ["min-age: 60"])
r = run("age.ms")
check("min-age", seen(r) == "w\\old.txt;" and "still being written" in r["out"], r)
loop("open.ms", 'for each E in files("w\\*.txt")', ['only-new: "w\\w.txt"'])
with open(path("w", "young.txt"), "a"):
    r = run("open.ms")
    check("open file and own list", seen(r) == "w\\future.txt;w\\old.txt;", r)
check("closed", seen(run("open.ms")) == "w\\young.txt;")
loop("own.ms", 'for each E in files("w\\old.txt")', ['only-new: "own.done"'],
     '  powershell "Add-Content $env:MS_F x"\n    inputs: ["F" -> "%E%"]\n')
r = run("own.ms")
check("own change", r["success"], r)
check("file changed by the loop is new", seen(run("own.ms")) == "w\\old.txt;")

# --- the file itself
loop("damaged.ms", 'for each E in ["0" "1"]', ['only-new: "damaged.done"'])
write("damaged.done", "my own text\n")
check("other file", "was not written by" in seen(run("damaged.ms")))
check("other file is unchanged", read("damaged.done") == "my own text\n")
write("damaged.done", lines[0] + "\n<<<<<<< HEAD\n")
check("damaged line", "damaged in line 2" in seen(run("damaged.ms")))
write("damaged.done", lines[0] + '\n{"entry":"0"}\n{"entry":"1","ti')
check("crash while writing", seen(run("damaged.ms")) == "1;")
check("whole again", seen(run("damaged.ms")) == "")
write("damaged.done", lines[0][:20])
check("crash at the beginning", seen(run("damaged.ms")) == "0;1;")
os.remove(path("damaged.done"))
check("deleted: from the beginning", seen(run("damaged.ms")) == "0;1;")
write("damaged.done", "\ufeff" + "\r\n".join([lines[0], '{"entry":"0"}', "", ""]))
check("saved by an editor", seen(run("damaged.ms")) == "1;")

# --- crash and second run at the same time
loop("crash.ms", 'for each E in ["1" "2" "3"]', ['only-new: "crash.done"'],
     '  if E = 2\n    powershell "Start-Sleep 30"\n  end\n')
p = start("crash.ms")
end = time.time() + 20
while time.time() < end and not (os.path.exists(path("crash.done")) and '"entry":"1"' in read("crash.done")):
    time.sleep(0.1)
check("second run", "running a second time" in seen(run("crash.ms")))
subprocess.run(["taskkill", "/f", "/t", "/pid", str(p.pid)], capture_output=True)
p.communicate()
loop("crash.ms", 'for each E in ["1" "2" "3"]', ['only-new: "crash.done"'])
check("after the crash", seen(run("crash.ms")) == "2;3;")

# --- wrong options
for options, part in ((['key: "id"'], '"key" is only possible together'),
                      (["forget-missing: true"], '"forget-missing" is only'),
                      (["min-age: 5"], '"min-age" is only'),
                      (['only-new: "o.done"', 'key: "id"'], "entries of a variable")):
    loop("wrong.ms", 'for each E in ["1"]', options)
    r = seen(run("wrong.ms"))
    check(part, part in r, r)
os.environ["MAKESTUDIO_SECRET_ONLYNEW_TEST"] = "very-secret-1"
write("secret.ms", 'makestudio 5\nsecret PW from "onlynew-test"\nfor each E in ["%PW%"]\n'
                   '  only-new: "s.done"\nend\n')
r = run("secret.ms")
check("password", "contains a password" in seen(r) and "very-secret" not in read("s.done") + r["out"], r)

# inside JSON the characters of the password are written in another way
os.environ["MAKESTUDIO_SECRET_ONLYNEW_TEST"] = 'pass"wo\\rd-9'
write("secret.ms", '''makestudio 5
secret PW from "onlynew-test"
powershell "@{ id = 1; list = @(@{ x = $env:MS_P }) } | ConvertTo-Json -Depth 5"
  inputs: ["P" -> "%PW%"]
  result: DATA
for each E in DATA
  only-new: "s2.done"
end
''')
r = run("secret.ms")
check("password in JSON", "contains a password" in seen(r) and "wo" not in read("s2.done"), (seen(r), read("s2.done")))

# --- both formats
loop("format.ms", 'for each E in files("in\\*.csv")', ['only-new: "x\\y.done"', "min-age: 5", "keep-going: true"])
for a, b in (("format.ms", "format.jmk"), ("format.jmk", "format2.ms")):
    subprocess.run([MS, "/convert", path(a), path(b)], capture_output=True, stdin=subprocess.DEVNULL)
a, b = (open(path(n), encoding="utf-8-sig").read().split() for n in ("format.ms", "format2.ms"))
check("converted", a == b, b)

shutil.rmtree(root, ignore_errors=True)
print(f"onlynew: {ok} ok, {failed} failed")
sys.exit(failed > 0)
