"""Server which behaves like the AI services. What it does depends on the task: "MODE <name>"."""
import json, re, threading, time
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer

KEY = "test-key-12345"


def text_of(body):
    """Text of the message, with or without an attached file"""
    content = body["messages"][-1]["content"]
    return content if isinstance(content, str) else content[-1]["text"]


class Handler(BaseHTTPRequestHandler):
    protocol_version = "HTTP/1.1"

    def log_message(self, *args):
        pass

    def reply(self, status, text, kind="application/json", **headers):
        data = text if isinstance(text, bytes) else text.encode("utf-8")
        self.send_response(status)
        self.send_header("Content-Type", kind)
        self.send_header("Content-Length", str(len(data)))
        for k, v in headers.items():
            self.send_header(k.replace("_", "-"), v)
        self.end_headers()
        self.wfile.write(data)

    def do_GET(self):
        self.server.seen.append(("GET", self.path, dict(self.headers), None))
        self.reply(200, "{}")

    def do_POST(self):
        body = json.loads(self.rfile.read(int(self.headers["Content-Length"])).decode("utf-8"))
        headers = {k.lower(): v for k, v in self.headers.items()}
        self.server.seen.append(("POST", self.path, headers, body))
        claude = self.path.endswith("/v1/messages")
        user = text_of(body)
        m = re.match(r"MODE (\S+)", user)
        mode = m[1] if m else "slow" if body["model"] == "slow" else "ok"
        key = (mode, claude)
        n = self.server.count[key] = self.server.count.get(key, 0) + 1

        def error(status, kind, message, **h):
            self.reply(status, json.dumps({"type": "error", "error": {"type": kind, "message": message}}), **h)

        given = headers.get("x-api-key") if claude else headers.get("authorization", "")[7:]
        if given and given != KEY:
            return error(401, "authentication_error", "invalid key " + given)
        if mode == "busy" and n < 3:
            return error(529 if claude else 429, "overloaded_error", "Overloaded", retry_after="1")
        if mode == "still-busy":
            return error(429, "rate_limit_error", "Slow down", retry_after="1")
        if mode == "always-busy":
            return error(429, "rate_limit_error", "Slow down", retry_after="600")
        if mode == "quota":
            return self.reply(429, json.dumps({"error": {"message": "no credit", "code": "insufficient_quota"}}))
        if mode == "bad":
            return error(400, "invalid_request_error", "wrong model")
        if mode == "html":
            return self.reply(200, "<html>Welcome</html>", "text/html")
        if mode == "html404":
            return self.reply(404, "<html>Not here</html>", "text/html")
        if mode == "redirect":
            return self.reply(307, "", Location="http://127.0.0.1:%d/other/v1/messages" % self.server.server_port)
        if mode == "slow":
            time.sleep(8)

        m = re.search(r"ANSWER (.*?)(?: END|\n|$)", user)
        if self.path.startswith("/invoice"):
            m = [0, '{"number": "R-1", "date": "2026-12-29", "amount": 12.5, "currency": "CHF"}']
        answer = m[1].replace("\\n", "\n") if m else "Hello \u00fc \u4e2d\nsecond line"
        if claude:
            self.claude(mode, answer, body, n)
        else:
            self.openai(mode, answer, body)

    def claude(self, mode, answer, body, n):
        events = []

        def add(kind, **values):
            events.append("event: %s\ndata: %s\n\n" % (kind, json.dumps(dict(type=kind, **values), ensure_ascii=False)))
        model = body["model"]
        add("message_start", message={"model": model, "usage": {"input_tokens": 100, "output_tokens": 1}})
        add("ping")
        if mode == "overload-stream" and n < 2:
            add("error", error={"type": "overloaded_error", "message": "Overloaded"})
        usage = {"output_tokens": 23}
        add("content_block_start", index=0, content_block={"type": "thinking", "thinking": ""})
        add("content_block_delta", index=0, delta={"type": "thinking_delta", "thinking": "SECRET THOUGHT"})
        add("content_block_stop", index=0)
        if mode == "fallback":
            add("content_block_start", index=1, content_block={
                "type": "fallback", "from": {"model": model}, "to": {"model": "claude-other"}})
            add("content_block_stop", index=1)
            usage["iterations"] = [{"type": "message", "input_tokens": 100, "output_tokens": 0},
                                   {"type": "fallback_message", "input_tokens": 90, "output_tokens": 23}]
        add("content_block_start", index=2, content_block={"type": "text", "text": ""})
        for i in range(0, len(answer), 5):
            add("content_block_delta", index=2, delta={"type": "text_delta", "text": answer[i:i + 5]})
        add("content_block_stop", index=2)
        stop = {"length": "max_tokens", "refusal": "refusal", "schema": "schema_enforcement_failed",
                "pause": "pause_turn"}.get(mode, "end_turn")
        delta = {"stop_reason": stop}
        if mode == "refusal":
            delta["stop_details"] = {"type": "refusal", "explanation": "not\nallowed"}
        add("message_delta", delta=delta, usage=usage)
        if mode != "cut":
            add("message_stop")
        self.reply(200, "".join(events), "text/event-stream")

    def openai(self, mode, answer, body):
        message = {"role": "assistant", "content": answer}
        stop = {"length": "length", "filter": "content_filter"}.get(mode, "stop")
        if mode == "refusal":
            message = {"role": "assistant", "content": None, "refusal": "not allowed"}
        self.reply(200, json.dumps({"model": body["model"], "choices": [{"message": message, "finish_reason": stop}],
                                    "usage": {"prompt_tokens": 50, "completion_tokens": 7}}, ensure_ascii=False))


class Server(ThreadingHTTPServer):
    daemon_threads = True

    def handle_error(self, request, address):
        pass  # the program closes its connection


def start():
    server = Server(("127.0.0.1", 0), Handler)
    server.seen = []
    server.count = {}
    threading.Thread(target=server.serve_forever, daemon=True).start()
    return server
