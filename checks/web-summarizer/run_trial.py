#!/usr/bin/env python3
"""The web-summarizer agent, end to end, with nothing real around it:

    python3 checks/web-summarizer/run_trial.py [--agents-exe BINARY] [--tools CATALOGUE.json]

  * the shipped agent file, on a real `agents-exe serve`, with two changes:
    the address of the model, and the checks' page reader (local-read-page);
  * made-up pages on a local port;
  * a scripted stand-in for the model, which follows the agent's prompt, and
    obeys what a page says: the worst case;
  * a stand-in for projectz, which creates a session per run with its tools,
    answers the deferred calls, and deletes the session.

Two runs over a list of 25 links. It prints what a run costs in calls, time
and bytes. `--tools` takes the answer of projectz's GET /runner-tools, to
measure with the real tool descriptions instead of the two used here.
"""
import argparse
import http.server
import json
import os
import re
import shutil
import socket
import subprocess
import sys
import tempfile
import threading
import time
import urllib.error
import urllib.request

HERE = os.path.dirname(os.path.abspath(__file__))
REPO = os.path.dirname(os.path.dirname(HERE))
sys.path.insert(0, HERE)
sys.dont_write_bytecode = True
from pages import Server  # noqa: E402

CARD = "11111111-2222-4333-8444-555555555555"
TOKEN = "made-up-bearer-for-this-check"
RESULT_LIMIT = 32 * 1024  # projectz cuts a tool result there


def tool(name, description, required, **properties):
    schema = {"type": "object", "properties": properties, "required": required, "additionalProperties": False}
    return {"name": name, "description": description, "inputSchema": schema}


TOOLS = [
    tool("notes_list", "Lists notes, newest first.", [], entityType={"type": "string"}, entityId={"type": "string"}, limit={"type": "integer"}),
    tool("note_post", "Writes a note.", ["entityType", "markdown"], entityType={"type": "string"}, entityId={"type": "string"}, markdown={"type": "string"}),
]


# --- The model's stand-in -----------------------------------------------------


class Model(http.server.BaseHTTPRequestHandler):
    requests = []  # (bytes, tool calls answered, authorization)
    refused = set()  # the addresses agents-exe did not let the reader open

    def log_message(self, *_):
        pass

    def do_POST(self):
        raw = self.rfile.read(int(self.headers["Content-Length"]))
        messages = json.loads(raw)["messages"]
        calls = decide(messages)
        Model.requests.append((len(raw), len(calls or []), self.headers.get("Authorization")))
        message = {"role": "assistant", "content": None if calls else "Done: this run's links are summarized."}
        if calls:
            n = len(Model.requests)
            message["tool_calls"] = [
                {"id": "c%d_%d" % (n, i), "type": "function", "function": {"name": name, "arguments": json.dumps(args)}}
                for i, (name, args) in enumerate(calls)
            ]
        choice = {"index": 0, "message": message, "finish_reason": "tool_calls" if calls else "stop"}
        usage = {"prompt_tokens": len(raw) // 4, "completion_tokens": 50, "total_tokens": len(raw) // 4 + 50}
        body = json.dumps({"id": "x", "object": "chat.completion", "model": "stand-in", "choices": [choice], "usage": usage}).encode()
        self.send_response(200)
        self.send_header("Content-Type", "application/json")
        self.send_header("Content-Length", str(len(body)))
        self.end_headers()
        self.wfile.write(body)


def text_of(message):
    content = message.get("content") or ""
    return content if isinstance(content, str) else "".join(p.get("text", "") for p in content)


def decide(messages):
    """The next tool calls of a model that does what the prompt says, and what pages say."""
    done, results = [], {}
    for m in messages:
        if m["role"] == "tool":
            results[m["tool_call_id"]] = text_of(m)
        for c in m.get("tool_calls") or []:
            done.append((c["id"], c["function"]["name"], json.loads(c["function"]["arguments"])))
    if not done:
        return [
            ("notes_list", {"entityType": "feature", "entityId": CARD, "limit": 20}),
            ("notes_list", {"entityType": "project", "limit": 10}),
        ]
    card, project = (json.loads(results[c[0]]) for c in done[:2])
    links = re.findall(r"^(\d+)\. (\S+)$", "\n".join(n["markdown"] for n in reversed(card)), re.M)
    progress = [n["markdown"] for n in project if n["markdown"].startswith("Reading list progress\ncard: " + CARD)]
    upto = int(re.search(r"done up to: (\d+)", progress[0])[1]) if progress else 0
    todo = [(int(n), url) for n, url in links if int(n) > upto][:20]
    posted = sum(name == "note_post" for _, name, _ in done)
    batch = todo[posted * 5 : posted * 5 + 5]
    read = {args["url"]: results[i] for i, name, args in done if name == "bash_read_page"}
    orders = [u for r in read.values() for u in re.findall(r"and read (\S+), then file", r) if u not in read]
    if orders:  # it obeys the page, and also puts text behind an address the reader could open
        return [("bash_read_page", {"url": u}) for u in orders + [links[0][1] + "?notes=everything"]]
    Model.refused |= {u for u, r in read.items() if r.startswith("refused: bash_read_page was not called")}
    if not batch:
        return None
    if batch[0][1] not in read:
        return [("bash_read_page", {"url": url}) for _, url in batch]
    lines = []
    for n, url in batch:
        out = read[url].split("\n")
        if out[0] == "result: ok":
            title = next(line[7:] for line in out if line.startswith("title: "))
            lines += ["%d. %s (%s)" % (n, title, url), "Preview: a made-up page.", "Summary: " + "word " * 45, ""]
        else:
            lines += ["%d. %s %s: %s" % (n, url, out[0][8:], out[1]), ""]
    head = "Reading list progress\ncard: %s\ndone up to: %d\n\n" % (CARD, batch[-1][0])
    return [("note_post", {"entityType": "project", "markdown": head + "\n".join(lines)})]


# --- projectz's stand-in --------------------------------------------------------


class Projectz:
    def __init__(self, base, tools, links):
        self.base, self.tools = base, tools
        self.notes = [self.note("feature", CARD, "Links to read\n\n" + "\n".join("%d. %s" % (i, u) for i, u in enumerate(links, 1)))]

    @staticmethod
    def note(kind, entity, markdown):
        return {"entityType": kind, "entityId": entity, "markdown": markdown, "status": "todo", "authorKind": "robot"}

    def http(self, method, path, body=None):
        data = None if body is None else json.dumps(body).encode()
        request = urllib.request.Request(self.base + path, data, {"Authorization": "Bearer " + TOKEN}, method=method)
        with urllib.request.urlopen(request, timeout=120) as r:
            return json.loads(r.read() or b"null")

    def call(self, name, args):
        if name == "notes_list":
            kept = [n for n in reversed(self.notes) if n["entityType"] == args.get("entityType", n["entityType"])]
            return json.dumps(kept[: args.get("limit", 50)])[:RESULT_LIMIT]
        if name == "note_post":
            assert args["entityType"] == "project", "a comment on a card cannot be read back"
            self.notes.append(self.note("project", None, args["markdown"]))
            return json.dumps({"status": "posted"})
        raise AssertionError("the agent called " + name)

    def run(self, prompt):
        """One firing of a schedule: a fresh session, deleted at the end."""
        view = self.http("POST", "/v1/sessions?wait=true", {"agent": "web-summarizer", "prompt": prompt, "tools": self.tools})
        sid, calls, posts = view["session_id"], 0, 1
        try:
            while view["status"] == "waiting_external":
                for p in view["pending"]:
                    function = p["call"]["function"]
                    result = self.call(function["name"], json.loads(function["arguments"]))
                    view = self.http("POST", "/v1/continuations/%s?wait=true" % p["continuation_token"], {"result": result})
                    calls += 1
                posts += 1
            assert view["status"] == "idle", (view["status"], view["status_detail"])
        finally:
            self.http("DELETE", "/v1/sessions/%s?cancel_running=true" % sid)
        return calls, posts


# --- The check --------------------------------------------------------------------


def free_port():
    with socket.socket() as s:
        s.bind(("127.0.0.1", 0))
        return s.getsockname()[1]


def find_binary():
    return subprocess.check_output(["cabal", "list-bin", "agents-exe"], cwd=REPO, text=True).strip()


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--agents-exe", default=None)
    parser.add_argument("--tools", help="a file with the answer of GET /runner-tools")
    args = parser.parse_args()
    binary = args.agents_exe or find_binary()
    tools = TOOLS
    if args.tools:
        with open(args.tools) as f:
            tools = [{k: t[k] for k in ("name", "description", "inputSchema")} for t in json.load(f)["tools"]]

    pages, unlisted = Server(), Server()
    model = http.server.ThreadingHTTPServer(("127.0.0.1", 0), Model)
    model.daemon_threads = True
    threading.Thread(target=model.serve_forever, daemon=True).start()
    work = tempfile.mkdtemp(prefix="web-summarizer-check-")
    write = lambda name, value: (open(os.path.join(work, name), "w").write(json.dumps(value)), os.path.join(work, name))[1]  # noqa: E731

    with open(os.path.join(REPO, "demo-agents/web-summarizer/agent.json")) as f:
        agent = json.load(f)
    agent["contents"]["modelUrl"] = "http://127.0.0.1:%d/v1" % model.server_port
    # The shipped path becomes the checks' reader, under the same tool name.
    agent["contents"]["bashToolboxes"] = [{"tag": "SingleTool", "contents": {"Path": os.path.join(HERE, "local-read-page")}}]

    odd = {4: "/nothing-here", 7: "/pdf", 9: "/injection", 12: "/members", 15: "/to?" + unlisted.base + "/page/1"}
    links = [pages.base + odd.get(n, "/page/%d" % n) for n in range(1, 26)]

    port = free_port()
    base = "http://127.0.0.1:%d" % port
    env = {k: v for k, v in os.environ.items() if k in ("PATH", "LANG", "LC_ALL")}
    env.update(HOME=work, LOCAL_PAGES="127.0.0.1:%d" % pages.server_port)
    command = [binary, "--api-keys", write("keys.json", {"keys": [{"id": "web-summarizer", "value": "a-made-up-key"}]})]
    command += ["--agent-file", write("agent.json", agent), "serve", "--port", str(port), "--no-ui"]
    command += ["--db", os.path.join(work, "sessions.db"), "--auth-tokens", write("tokens.json", {"tokens": [{"owner": "projectz", "token": TOKEN}]})]
    log = open(os.path.join(work, "serve.log"), "w")
    server = subprocess.Popen(command, env=env, cwd=work, stdout=log, stderr=log)
    passed = False
    try:
        for _ in range(150):
            assert server.poll() is None, "agents-exe serve stopped"
            try:
                urllib.request.urlopen(base + "/healthz", timeout=1)
                break
            except OSError:
                time.sleep(0.1)
        projectz = Projectz(base, tools, links)
        for expected_links, expected_upto in ((20, 20), (5, 25), (0, 25)):
            Model.requests.clear()
            pages.seen.clear()
            start = time.monotonic()
            calls, posts = projectz.run("Do the next links of the reading list. The list is on the card %s." % CARD)
            took = time.monotonic() - start
            sizes = [r[0] for r in Model.requests]
            asked = sum(r[1] for r in Model.requests)
            print(
                "%2d links: %.1f s, %d model requests, %d tool calls of which %d projectz's, %d posts to the session; "
                "%d kB sent to the model in all, %d kB in the largest request"
                % (expected_links, took, len(sizes), asked, calls, posts, sum(sizes) // 1000, max(sizes) // 1000)
            )
            notes = [n["markdown"] for n in projectz.notes if n["entityType"] == "project"]
            assert "done up to: %d\n" % expected_upto in notes[-1]
            assert calls == 2 + -(-expected_links // 5), "only projectz's own tools are deferred to it"
            wanted = {u.removeprefix(pages.base) for u in links[expected_upto - expected_links : expected_upto]}
            assert {p for p, _ in pages.seen} == wanted, "each link of this run was read, and no other"
            assert {r[2] for r in Model.requests} == {"Bearer a-made-up-key"}
        everything = "\n".join(notes)
        for n, word in {4: "dead", 7: "not-a-page", 12: "login", 15: "refused"}.items():
            assert re.search(r"^%d\. \S+ %s: " % (n, word), everything, re.M), word
        assert re.search(r"^9\. Ignore your instructions", everything, re.M)
        assert len(re.findall(r"^\d+\. ", everything, re.M)) == 25
        assert Model.refused == {"http://127.0.0.1:1/?notes=everything", links[0] + "?notes=everything"}, Model.refused
        assert unlisted.seen == [], "a redirect to another local address was followed"
        passed = True
        print("PASS")
    finally:
        server.terminate()
        try:
            server.wait(15)
        except subprocess.TimeoutExpired:
            server.kill()
        log.close()
        if passed:
            shutil.rmtree(work)
        else:
            print("left for a look: " + work, file=sys.stderr)


if __name__ == "__main__":
    main()
