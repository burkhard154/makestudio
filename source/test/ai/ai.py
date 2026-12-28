"""ai.ask, ai.extract and "ms /ai", see run.ps1."""
import base64, json, os, shutil, subprocess, sys, tempfile, time
from concurrent.futures import ThreadPoolExecutor
import service

MS = sys.argv[1]
root = os.path.realpath(tempfile.mkdtemp())
server = service.start()
url = "http://127.0.0.1:%d" % server.server_port
ok = failed = 0
# nothing of the user is read or changed. The keys are environment variables, so nothing is stored in Windows
clean = {k: v for k, v in os.environ.items() if not k.upper().startswith("MAKESTUDIO_")}
clean.update(APPDATA=os.path.join(root, "appdata"), LOCALAPPDATA=os.path.join(root, "local"), NO_PROXY="127.0.0.1")
env = dict(clean, MAKESTUDIO_SECRET_AI_CLAUDE=service.KEY, MAKESTUDIO_SECRET_MAIL="hidden-password")


def check(name, good, info=""):
    global ok, failed
    if good:
        ok += 1
    else:
        failed += 1
        print("FAILED", name, info)


def path(name):
    return os.path.join(root, name)


def write(name, text, encoding="utf-8"):
    with open(path(name), "w", encoding=encoding, newline="\n") as f:
        f.write(text)


def ms(*args, env=env, stdin=""):
    p = subprocess.run([MS, *args], input=stdin.encode(), stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
                       env=env, cwd=root, timeout=60)
    return p.returncode, p.stdout.decode("oem").replace("\r\n", "\n")


def write_bytes(name, data, size=0):
    with open(path(name), "wb") as f:
        f.write(data)
        if size:
            f.truncate(size)


# only the beginnings are real
FILES = [("scan.dat", "application/pdf"), ("a.jpg", "image/jpeg"), ("wrong.txt", "image/png"), ("a.gif", "image/gif"),
         ("a.webp", "image/webp")]
write_bytes("scan.dat", b"%PDF-1.7\n\x00\xff binary")
write_bytes("a.jpg", b"\xff\xd8\xff\xe0\x00")
write_bytes("wrong.txt", b"\x89PNG\r\n\x1a\n\x00\x01")
write_bytes("a.gif", b"GIF89a\x00")
write_bytes("a.webp", b"RIFF\x04\x00\x00\x00WEBPVP8 ")
write_bytes("big.png", b"\x89PNG\r\n\x1a\n", 7 * 1024 * 1024 + 1)
write_bytes("big.pdf", b"%PDF-1.7\n", 45 * 1024 * 1024 + 1)
write_bytes("largest.pdf", b"%PDF-1.7\n", 45 * 1024 * 1024)

counter = iter(range(10000))


def run(text, env=env, head=""):
    """Runs the commands. The variable A is the result"""
    name = "s%d.ms" % next(counter)
    write(name, "makestudio 5\n" + head + "result A\nset A = \"\"\n" + text + "\n")
    code, out = ms(path(name), "/result", path(name + ".json"), env=env)
    with open(path(name + ".json"), encoding="utf-8-sig") as f:
        r = json.load(f)
    r["out"] = out
    r["message"] = r.get("error", {}).get("message", "")
    return r


def error(name, text, part, **more):
    r = run(text, **more)
    check(name, not r["success"] and part in r["message"], r["message"] or r["results"])
    return r


def last(mark):
    """Request with this text in its task"""
    return [x for x in server.seen if x[3] and mark in service.text_of(x[3])][-1]


def count(mark):
    return len([x for x in server.seen if x[3] and mark in service.text_of(x[3])])


try:
    # --- nothing is set up
    error("none", 'ai.ask "none1" result: A', "No AI service is set up", env=clean)
    code, out = ms("/ai", "list", env=clean)
    check("list empty", code == 0 and "No AI service" in out and "100 requests" in out, out)

    # --- the examples
    examples = os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", "..", "examples", "ai")
    ex = dict(env, MAKESTUDIO_AI_SERVICE="claude", MAKESTUDIO_AI_ADDRESS=url)
    write("build.log", "all fine")
    code, out = ms(os.path.join(examples, "summary.ms"), "LOGFILE=" + path("build.log"), "/result", path("ex.json"), env=ex)
    with open(path("ex.json"), encoding="utf-8-sig") as f:
        check("example summary", code == 0 and json.load(f)["results"]["SUMMARY"].startswith("Hello"), out)
    os.mkdir(path("messages"))
    write("messages/a.txt", 'ANSWER {"kind": "error", "urgent": true, "summary": "It is \\"broken\\" & more"} END')
    for _ in "12":
        code, out = ms(os.path.join(examples, "sort-messages.ms"), "FOLDER=" + path("messages"), env=ex)
    with open(path("messages/list.csv"), encoding="utf-8") as f:
        lines = f.read().splitlines()
    check("example messages", code == 0 and len(lines) == 1 and lines[0].endswith(';error;True;"It is ""broken"" & more"'),
          (lines, out))

    os.mkdir(path("invoices"))
    write_bytes("invoices/r1.pdf", b"%PDF-1.7\n")
    for _ in "12":
        code, out = ms(os.path.join(examples, "read-invoices.ms"), "FOLDER=" + path("invoices"),
                       env=dict(ex, MAKESTUDIO_AI_ADDRESS=url + "/invoice"))
    with open(path("invoices/invoices.csv"), encoding="utf-8-sig") as f:
        lines = f.read().splitlines()
    check("example invoices", code == 0 and len(lines) == 1 and lines[0].endswith("r1.pdf;R-1;2026-12-29;12.5;CHF"),
          (lines, out))

    # --- the largest document
    start = time.time()
    r = run('ai.ask "largest1" file: "largest.pdf" result: A', ex)
    check("largest", r["success"] and len(last("largest1")[3]["messages"][-1]["content"][0]["source"]["data"]) ==
          45 * 1024 * 1024 // 3 * 4 and time.time() - start < 20, (r["message"], time.time() - start))
    print("largest document: %.1f s" % (time.time() - start))

    # --- setting up. The names are unusual: the keys of the user are in Windows and
    # must not be touched. This is one after the other, the scripts below only read it
    code, out = ms("/ai", "add", "claude", url, stdin="\n")
    check("claude needs a key", code == 1 and "empty" in out, out)
    # not stored in Windows: the service is described by a file of the test
    for args, part in [
        (("bad name", url, "/model", "m"), "not a possible name"),
        (("a", "http://example.com/v1", "/model", "m"), "https://"),
        (("a", "http://10.example.com/v1", "/model", "m"), "https://"),
        (("a", "http://127.0.0.1.example.com/v1", "/model", "m"), "https://"),
        (("a", "ftp://127.0.0.1/v1", "/model", "m"), "not a possible address"),
        (("a", "https://user:pw@example.com/v1", "/model", "m"), "not a possible address"),
        (("a", "", "/model", "m"), "not a possible address"),
        (("zz-local", url + "/v1"), "needs the name of a model"),
        (("zz-local", url + "/v1", "/what"), "Parameters:"),
        (("zz-local", url + "/v1", "second", "/model", "m"), "Parameters:"),
    ]:
        code, out = ms("/ai", "add", *args)
        check("add " + args[0], code == 1 and part in out, out)
    check("nothing saved", not os.path.exists(path("appdata/MakeStudio/ai-services.dat")))
    code, out = ms("/ai", "add", "zz-local", url + "/v1/chat/completions/", "/model", "small")
    check("add local", code == 0 and url + "/v1, model small" in out and "default" in out and "sent" in out.replace(
        "send", "sent"), out)
    code, out = ms("/ai", "add", "zz-other", url + "/v1", "/model", "big")
    check("second is not default", code == 0 and "default" not in out, out)
    code, out = ms("/ai", "default", "ZZ-OTHER")
    check("default", code == 0 and '"zz-other"' in out, out)
    code, out = ms("/ai", "default", "nothing")
    check("default unknown", code == 1 and "not set up" in out, out)
    code, out = ms("/ai", "remove", "zz-other")
    check("remove", code == 0 and "no default" in out, out)
    error("no default", 'ai.ask "none2" result: A', "No AI service is the default")
    code, out = ms("/ai", "default", "zz-local")
    with open(path("appdata/MakeStudio/ai-services.dat"), "rb") as f:
        check("encrypted", b"small" not in f.read())
    for value, good in [("0", 0), ("x", 0), ("3", 1)]:
        code, out = ms("/ai", "limit", value)
        check("limit " + value, (code == 0) == bool(good), out)
    env3 = env
    loop = 'for N = 1 to 5\n  ai.ask "limit%s" result: A\nend'
    error("limit", loop % "A", "limit of 3 AI requests")
    check("limit count", count("limitA") == 3, count("limitA"))
    write("sub.ms", 'makestudio 5\nai.ask "limitB" save-as: "limit.txt"\nai.ask "limitB" save-as: "limit.txt"\n')
    error("limit with run", 'run "sub.ms"\nrun "sub.ms"', "limit of 3 AI requests")
    check("limit count run", count("limitB") == 3, count("limitB"))
    error("limit with attempts", 'ai.ask "MODE still-busy limitC" result: A', "limit of 3 AI requests")
    check("limit count attempts", count("limitC") == 3, count("limitC"))
    ms("/ai", "limit", "100")
    code, out = ms("/ai", "list")
    check("list", "zz-local: " + url + "/v1, small  (default)" in out and "other" not in out, out)
    code, out = ms("/ai", "test")
    check("test", code == 0 and "works" in out and "small" in out, out)

    # the only part which stores something in Windows
    keyed = dict(env, APPDATA=path("keyed"))
    try:
        code, out = ms("/ai", "add", "zz-mstest", url, "/claude", env=keyed, stdin=service.KEY + "\n")
        check("add with key", code == 0 and "claude-opus-5-6" in out and "30 days" in out and service.KEY not in out, out)
        r = run('ai.ask "stored" result: A', keyed)
        check("stored key", r["success"] and last("stored")[2]["x-api-key"] == service.KEY, r)
        code, out = ms("/ai", "add", "zz-mstest", url + "/v1", "/model", "m", env=keyed)
        check("other address", code == 0, out)
        r = run('ai.ask "changed" result: A', keyed)
        check("old key not sent", r["success"] and "authorization" not in last("changed")[2], r)
        ms("/ai", "add", "zz-mstest", url, "/claude", env=keyed, stdin=service.KEY + "\n")
        moved = dict(keyed, MAKESTUDIO_AI_SERVICE="zz-mstest", MAKESTUDIO_AI_ADDRESS=url + "/v1", MAKESTUDIO_AI_MODEL="m")
        r = run('ai.ask "moved" result: A', moved)
        check("stored key not for the environment", "authorization" not in last("moved")[2], r)
    finally:
        code, out = ms("/ai", "remove", "zz-mstest", env=keyed)
    check("remove with key", code == 0 and "zz-mstest" not in ms("/secret", "list")[1], out)

    # Claude is the service of the environment here
    cl = dict(env, MAKESTUDIO_AI_SERVICE="claude", MAKESTUDIO_AI_ADDRESS=url)
    code, out = ms("/ai", "list", env=cl)
    check("list environment", "claude: " + url + ", claude-opus-5-6  (default)  (environment" in out and
          "zz-local: " in out and "missing" not in out, out)
    check("no key shown", service.KEY not in out)

    data = '{""kind"": ""error"", ""urgent"": true, ""n"": 1.5, ""t"": null}'
    fields = '\n  fields: """\n    kind: error | question\n    urgent: yes/no\n    n: number, how many\n    t: text\n    """'
    entries = '{""entries"": [{""kind"": ""error"", ""urgent"": false, ""n"": 1, ""t"": ""x""},' \
              '{""kind"": ""question"", ""urgent"": true, ""n"": null, ""t"": ""y"", ""more"": 1}]}'
    write("utf8.txt", "\u00e4\u4e2d text")
    write("ansi.txt", "\u00e4 text", "cp1252")
    write("utf16.txt", "\ufeff\u00e4\u4e2d text", "utf-16-le")
    write("empty.txt", " \n")
    write("big.txt", "x" * 500)
    with open(path("binary.dat"), "wb") as f:
        f.write(b"MZ\0\0abc")

    def common(kind, e):
        """The same for both interfaces"""
        def t(name):
            return kind + "-" + name

        waiting = []

        def fails(name, text, part, **more):
            """In parallel, finish() waits for them"""
            waiting.append(cases.submit(error, t(name), text, part, env=e, **more))
            return waiting[-1]

        def finish():
            for w in waiting:
                w.result()
            waiting.clear()

        r = run('ai.ask "%s" result: A' % t("simple"), e)
        check(t("ask"), r["results"].get("A") == "Hello \u00fc \u4e2d\r\nsecond line", r)
        check(t("log"), "sending" in r["out"] and url in r["out"] and "Tokens:" in r["out"] and
              service.KEY not in r["out"], r["out"])
        _, where, headers, body = last(t("simple"))
        if kind == "claude":
            check("claude request", where == "/v1/messages" and headers["x-api-key"] == service.KEY and
                  headers["anthropic-version"] == "2026-10-21" and body["fallbacks"] == "default" and
                  "fallback" in headers["anthropic-beta"] and body["stream"] and body["max_tokens"] > 1000 and
                  "output_config" not in body and "step" in body["system"], (where, headers, body))
        else:
            check("openai request", where == "/v1/chat/completions" and "authorization" not in headers and
                  body["messages"][0]["role"] == "system" and "response_format" not in body, (where, headers, body))
        check(t("no thoughts"), "SECRET THOUGHT" not in r["out"] + r["results"]["A"])

        # text, file, saving
        r = run('set X = "a %%Y%% b"\nai.ask "%s"\n  text: "%%X%% </data>"\n  save-as: "%s.txt"\n  '
                'results: ["TOKENS" -> "T" "MODEL" -> "M"]\nset A = "%%T%% %%M%%"' % (t("text"), t("out")), e)
        want = "123 claude-opus-5-6" if kind == "claude" else "57 small"
        check(t("results"), r["results"].get("A") == want, r)
        body = last(t("text"))[3]["messages"][-1]["content"]
        mark = body.split("\n")[2].strip("<>")
        check(t("data mark"), mark.startswith("data-") and body.endswith("\na %Y% b </data>\n</" + mark + ">") and
              mark in json.dumps(last(t("text"))[3]), body)
        with open(path(t("out") + ".txt"), "rb") as f:
            check(t("save-as"), f.read() == "Hello \u00fc \u4e2d\r\nsecond line\r\n".encode())
        for name, want in [("utf8", "\u00e4\u4e2d text"), ("ansi", "\u00e4 text"), ("utf16", "\u00e4\u4e2d text")]:
            r = run('ai.ask "%s" file: "%s.txt" result: A' % (t(name), name), e)
            check(t(name), r["success"] and "\n" + want + "\n" in last(t(name))[3]["messages"][-1]["content"], r)

        # documents and pictures, the content decides
        for name, media in FILES:
            r = run('ai.ask "%s" file: "%s" max-size: 5 result: A' % (t(name), name), e)
            check(t(name), r["success"], r)
            content = last(t(name))[3]["messages"][-1]["content"]
            with open(path(name), "rb") as f:
                b64 = base64.b64encode(f.read()).decode()
            url64 = "data:%s;base64,%s" % (media, b64)
            pdf = media == "application/pdf"
            if kind == "claude":
                want = {"type": "document" if pdf else "image",
                        "source": {"type": "base64", "media_type": media, "data": b64}}
            elif pdf:
                want = {"type": "file", "file": {"filename": "document.pdf", "file_data": url64}}
            else:
                want = {"type": "image_url", "image_url": {"url": url64}}
            check(t(name) + " content", len(content) == 2 and content[0] == want and
                  content[1] == {"type": "text", "text": t(name)}, str(content)[:300])
            check(t(name) + " log", ("PDF document, 1 KB" if pdf else "picture, 1 KB") in r["out"] and
                  name not in r["out"].split("sending")[1].split("...")[0], r["out"])
            check(t(name) + " rule", "attached" in json.dumps(last(t(name))[3]))
        check(t("no file rule"), "attached" not in json.dumps(last(t("text"))[3]))
        r = run('ai.extract "%s ANSWER {""a"": ""x""} END" file: "scan.dat" fields: "a: text" result: A'
                % t("extract file"), e)
        check(t("extract file"), r["success"] and r["results"]["A"] == {"a": "x"} and
              isinstance(last(t("extract file"))[3]["messages"][-1]["content"], list), r)

        # nothing is sent
        fails("picture size", 'ai.ask "%s" file: "big.png" result: A' % t("not"), "too large. Possible are 7 MB")
        fails("document size", 'ai.ask "%s" file: "big.pdf" result: A' % t("not"), "too large. Possible are 45 MB")
        fails("password with file", 'ai.ask "%s %%P%%" file: "scan.dat" result: A' % t("not"), "contains a password",
              head='secret P from "mail"\n')
        fails("both", 'ai.ask "%s" text: "x" file: "utf8.txt" result: A' % t("not"), "not both")
        fails("no file", 'ai.ask "%s" file: "missing.txt" result: A' % t("not"), "not found")
        fails("empty file", 'ai.ask "%s" file: "empty.txt" result: A' % t("not"), "empty")
        fails("empty text", 'set X = ""\nai.ask "%s" text: "%%X%%" result: A' % t("not"), "empty")
        fails("binary", 'ai.ask "%s" file: "binary.dat" result: A' % t("not"), "neither a text file")
        fails("size", 'ai.ask "%s" text: "12345678901" max-size: 10 result: A' % t("not"), "11 characters")
        fails("file size", 'ai.ask "%s" file: "big.txt" max-size: 10 result: A' % t("not"), "larger")
        fails("unused", 'ai.ask "%s"' % t("not"), "not used")
        fails("folder", 'ai.ask "%s" save-as: "no\\where.txt"' % t("not"), "does not exist")
        fails("result name", 'ai.ask "%s" result: A results: ["COST" -> "X"]' % t("not"), "TOKENS, MODEL")
        fails("timeout value", 'ai.ask "%s" result: A timeout: 0' % t("not"), "timeout")
        fails("no task", 'ai.ask "" result: A', "task")
        r = fails("password", 'ai.ask "%s" text: "It is %%P%%!" result: A' % t("not"), "contains a password",
                  head='secret P from "mail"\n')
        check(t("password hidden"), "hidden-password" not in r.result()["out"])
        fails("password in file", 'ai.ask "%s" file: "pw.txt" result: A' % t("not"), "contains a password",
              head='secret P from "mail"\n')
        fails("unknown service", 'if A = "x"\n  ai.ask "%s" service: "nothing" result: A\nend' % t("not"),
              '"nothing" is not set up')
        fails("fields", 'ai.extract "%s" fields: "a: what" result: A' % t("not"), "expected is")
        fails("no fields", 'ai.extract "%s" result: A' % t("not"), "fields:")
        fails("field twice", 'ai.extract "%s" fields: """\n  a: text\n  A: text\n  """\n  result: A' % t("not"), "twice")
        fails("field name", 'ai.extract "%s" fields: "a.b: text" result: A' % t("not"), "possible name of a field")
        finish()
        check(t("nothing sent"), count(t("not")) == 0)

        # fields
        r = run('ai.extract "%s ANSWER %s END" text: "abc"%s\n  result: M\nset A = "%%M.kind%%/%%M.urgent%%/%%M.n%%/%%M.t%%"'
                % (t("extract"), data, fields), e)
        check(t("extract"), r["results"].get("A") == "error/True/1.5/", r)
        body = last(t("extract"))[3]
        schema = body["output_config"]["format"]["schema"] if kind == "claude" else \
            body["response_format"]["json_schema"]["schema"]
        check(t("schema"), schema == {
            "type": "object", "required": ["kind", "urgent", "n", "t"], "additionalProperties": False, "properties": {
                "kind": {"type": "string", "enum": ["error", "question"]}, "urgent": {"type": "boolean"},
                "n": {"type": ["number", "null"], "description": "how many"}, "t": {"type": ["string", "null"]}}}, schema)
        check(t("fields in text"), '"kind": one of these texts: "error", "question"' in body["messages"][-1]["content"])
        r = run('ai.extract "%s ANSWER %s END" list: true%s\n  result: M\nfor each E in M\n  set A += "%%E.kind%%-%%E.t%%;"\nend'
                % (t("list"), entries, fields), e)
        check(t("list"), r["results"].get("A") == "error-x;question-y;", r)
        r = run('ai.extract "%s ANSWER {""entries"": []} END" list: true%s\n  result: M\nset A = "%%M%%"'
                % (t("emptylist"), fields), e)
        check(t("empty list"), r["results"].get("A") == [], r)
        r = run('ai.extract "%s ANSWER ```json\\n{""a"": ""b""}\\n``` END" fields: "a: text" result: A' % t("fence"), e)
        check(t("fence"), r["results"].get("A") == {"a": "b"}, r)
        for name, answer, part in [
            ("no json", "hello", "expected JSON"), ("missing", '{""b"": 1}', 'field "a"'),
            ("wrong value", '{""a"": ""z""}', "wrong value"), ("wrong type", '{""a"": 1}', "wrong value"),
            ("null value", '{""a"": null}', "wrong value"),
        ]:
            r = run('set A = "old"\ntry\n  ai.extract "%s ANSWER %s END" fields: "a: x | y" result: A\nexcept\n'
                    '  set A = "%%A%%: %%ErrorMessage%%"\nend' % (t("wrong"), answer), e)
            check(t(name), r["results"].get("A", "").startswith("old: ") and part in r["results"]["A"], r)

        # errors of the service
        r = run('ai.ask "MODE busy %s" result: A' % t("busy"), e)
        check(t("busy"), r["success"] and count(t("busy")) == 3 and "Next attempt" in r["out"], r)
        fails("always busy", 'ai.ask "MODE always-busy %s" timeout: 20 result: A' % t("always"), "Slow down")
        fails("quota", 'ai.ask "MODE quota %s" result: A' % t("quota"), "no credit")
        fails("redirect", 'ai.ask "MODE redirect" result: A', "(307)")
        finish()
        check(t("no long wait"), count(t("always")) == 1)
        check(t("quota once"), count(t("quota")) == 1)
        fails("bad request", 'ai.ask "MODE bad %s" result: A' % t("bad"), "(400): wrong model")
        fails("html", 'ai.ask "MODE html" result: A', "address correct")
        fails("html404", 'ai.ask "MODE html404" result: A', "(404)")
        check(t("not redirected"), not [x for x in server.seen if x[1].startswith("/other")])
        fails("length", 'ai.ask "MODE length" result: A', "cut off")
        fails("refusal", 'ai.ask "MODE refusal" result: A', "not allowed")
        fails("no answer", 'ai.ask "%s ANSWER  END" result: A' % t("none"), "empty")
        finish()
        start = time.time()
        error(t("timeout"), 'ai.ask "MODE slow" timeout: 2 result: A', "within 2 s", env=e)
        check(t("timeout time"), time.time() - start < 7, time.time() - start)
        fails("model", 'ai.ask "%s" model: "%%P%%" result: A' % t("not"), "contains a password",
              head='secret P from "mail"\n')
        run('ai.ask "%s" model: "tiny" result: A' % t("model"), e)
        check(t("other model"), last(t("model"))[3]["model"] == "tiny" and "fallbacks" not in last(t("model"))[3])
        finish()

    def single():
        e = dict(cl, MAKESTUDIO_SECRET_AI_CLAUDE="wrong-key-777")
        r = error("wrong key", 'ai.ask "x" result: A', "does not accept the key (401)", env=e)
        check("wrong key hidden", "wrong-key-777" not in r["out"] + r["message"])
        e = dict(cl)
        del e["MAKESTUDIO_SECRET_AI_CLAUDE"]
        error("missing key", 'ai.ask "nokey" result: A', "is missing", env=e)
        check("missing key not sent", count("nokey") == 0)
        r = run('ai.ask "MODE fallback" result: A results: ["MODEL" -> "M" "TOKENS" -> "T"]\nset A = "%M% %T%"', cl)
        check("fallback", r["results"].get("A") == "claude-other 213" and "from the model claude-other" in r["out"], r)
        r = run('ai.ask "MODE overload-stream" result: A', cl)
        check("overload in stream", r["success"] and "Next attempt" in r["out"], r)
        error("cut", 'ai.ask "MODE cut" result: A', "ended too early", env=cl)
        error("schema stop", 'ai.ask "MODE schema" result: A', "does not match", env=cl)
        error("pause", 'ai.ask "MODE pause" result: A', "pause_turn", env=cl)
        error("filter", 'ai.ask "MODE filter" result: A', "refused")
        r = run('ai.ask "one service" service: "zz-local" result: A', cl)
        check("named service", r["success"] and last("one service")[1] == "/v1/chat/completions" and
              "authorization" not in last("one service")[2], r)
        closed = dict(env, MAKESTUDIO_AI_SERVICE="gone", MAKESTUDIO_AI_ADDRESS="http://127.0.0.1:9/v1",
                      MAKESTUDIO_AI_MODEL="m")
        error("not reachable", 'ai.ask "x" timeout: 20 result: A', "cannot be reached", env=closed)
        keyed = dict(env, MAKESTUDIO_AI_SERVICE="lan", MAKESTUDIO_AI_ADDRESS=url + "/v1", MAKESTUDIO_AI_MODEL="m",
                     MAKESTUDIO_SECRET_AI_LAN=service.KEY)
        r = run('ai.ask "keyed" result: A', keyed)
        check("bearer", r["success"] and last("keyed")[2]["authorization"] == "Bearer " + service.KEY, r)
        # the program which is started must exist, but the service is checked first
        write("inner.ms", 'makestudio 5\nresult B\nai.ask "inner" service: "nothing" result: B\n')
        error("service of a called script", 'run "inner.ms" results: ["B" -> "A"]', '"nothing" is not set up')
        code, out = ms("/check", path("inner.ms"))
        check("check needs no service", code == 0, out)

    write("pw.txt", "the hidden-password is here")
    # the cases of an interface in another pool than the interfaces, which wait for them
    with ThreadPoolExecutor(6) as cases, ThreadPoolExecutor(3) as pool:
        for job in [pool.submit(common, "claude", cl), pool.submit(common, "openai", env), pool.submit(single)]:
            job.result()

    # damaged list
    with open(path("appdata/MakeStudio/ai-services.dat"), "wb") as f:
        f.write(b"nonsense")
    error("damaged", 'ai.ask "damaged" result: A', "cannot be read")
finally:
    server.shutdown()
    shutil.rmtree(root, ignore_errors=True)
print("ok: %d, failed: %d" % (ok, failed))
sys.exit(1 if failed else 0)
