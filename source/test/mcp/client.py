"""Talks to the MCP server like an AI tool."""
import json, os, subprocess, sys, threading, queue, time

MS = sys.argv[1]
MODERN = "2026-07-28"
META = {"io.modelcontextprotocol/protocolVersion": MODERN,
        "io.modelcontextprotocol/clientCapabilities": {}}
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


def finish(name):
    print(f"{name}: {passed} ok, {failed} failed")
    sys.exit(failed > 0)


def atoms():
    """Names in the global table of Windows which belong to the VCL, see msAtoms.pas"""
    import ctypes
    b = ctypes.create_unicode_buffer(300)
    return sum(1 for a in range(0xC000, 0x10000)
               if ctypes.windll.kernel32.GlobalGetAtomNameW(a, b, 300)
               and b.value.startswith(("ControlOfs", "WndProcPtr", "Delphi")))
