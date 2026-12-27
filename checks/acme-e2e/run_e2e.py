"""agents-exe serve --acme-*, against Pebble (Let's Encrypt's test server) on
this machine: a real ACME exchange, on high ports, with nothing outside.

  python3 checks/acme-e2e/run_e2e.py --pebble PATH --challtestsrv PATH [--renewal]

Needs openssl, a built agents-exe (cabal list-bin agents-exe) and two binaries
of a Pebble release (https://github.com/letsencrypt/pebble/releases): `pebble`
and `pebble-challtestsrv`, which resolves every name to 127.0.0.1. Takes about
half a minute; --renewal, which waits for a short-lived certificate to be
renewed, two minutes more.
"""
import argparse
import http.client
import json
import os
import signal
import socket
import ssl
import stat
import subprocess
import sys
import tempfile
import threading
import time
import urllib.request

REPO = os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
DOMAINS = ["agents.example.com", "www.example.com"]
TOKEN = "e2e-token"

processes = []
wide = set()  # private files or directories seen open to others, at any time


def free_port():
    with socket.socket() as s:
        s.bind(("127.0.0.1", 0))
        return s.getsockname()[1]


def check(what, ok, detail=""):
    print(f"[acme-e2e] {'ok  ' if ok else 'FAIL'} {what}{'' if ok else ': ' + str(detail)}", flush=True)
    if not ok:
        sys.exit(1)


def start(cmd, log, **kw):
    out = open(log, "ab")
    p = subprocess.Popen(cmd, stdout=out, stderr=subprocess.STDOUT, **kw)
    processes.append(p)
    return p


def stop(p):
    if p.poll() is None:
        p.send_signal(signal.SIGTERM)
        try:
            p.wait(20)
        except subprocess.TimeoutExpired:
            p.kill()
            p.wait()
    return p.returncode


def eventually(what, probe, seconds=40):
    deadline = time.time() + seconds
    last = "nothing yet"
    while time.time() < deadline:
        try:
            found = probe()
            if found:
                return found
        except OSError as e:
            last = e
        time.sleep(0.1)
    check(what, False, f"not within {seconds} s ({last})")


def records(log):
    found = []
    for line in open(log, errors="replace"):
        try:
            found.append(json.loads(line))
        except ValueError:
            pass
    return found


def kinds(log, kind):
    return [r for r in records(log) if r.get("kind") == kind]


def watch_modes(root):
    """Record anything under root that others could access, as often as we can look."""
    while True:
        for parent, dirs, files in os.walk(root):
            for name in dirs + files + [""]:
                path = os.path.join(parent, name)
                try:
                    if os.stat(path).st_mode & 0o077 and "certificate.pem" not in name:
                        wide.add(path)
                except OSError:
                    pass
        time.sleep(0.0005)


def certificates(work):
    """A CA of our own, and Pebble's certificate for its API."""

    def openssl(*args):
        subprocess.run(["openssl", *args], check=True, cwd=work, capture_output=True)

    openssl("req", "-x509", "-newkey", "rsa:2048", "-nodes", "-keyout", "ca.key", "-out", "ca.pem", "-days", "2", "-subj", "/CN=acme-e2e", "-addext", "keyUsage=critical,keyCertSign,cRLSign")
    openssl("req", "-newkey", "rsa:2048", "-nodes", "-keyout", "api.key", "-out", "api.csr", "-subj", "/CN=localhost")
    with open(os.path.join(work, "ext"), "w") as f:
        f.write("subjectAltName=DNS:localhost,IP:127.0.0.1\nauthorityKeyIdentifier=keyid\n")
    openssl("x509", "-req", "-in", "api.csr", "-CA", "ca.pem", "-CAkey", "ca.key", "-CAcreateserial", "-out", "api.pem", "-days", "2", "-extfile", "ext")
    return os.path.join(work, "ca.pem")


def https_get(port, name, path, roots, headers=None):
    """GET over TLS, verifying the chain and the name; the serial number and the response."""
    context = ssl.create_default_context(cadata=roots)
    with socket.create_connection(("127.0.0.1", port), 10) as raw, context.wrap_socket(raw, server_hostname=name) as tls:
        serial = tls.getpeercert()["serialNumber"]
        lines = [f"GET {path} HTTP/1.1", f"Host: {name}", "Connection: close"] + [f"{k}: {v}" for k, v in (headers or {}).items()]
        tls.sendall(("\r\n".join(lines) + "\r\n\r\n").encode())
        data = b""
        while chunk := tls.recv(65536):
            data += chunk
    return serial, int(data.split()[1]), data


def http_get(port, host, path, method="GET"):
    c = http.client.HTTPConnection("127.0.0.1", port, timeout=10)
    c.request(method, path, headers={"Host": host})
    r = c.getresponse()
    return r.status, r.getheader("Location"), r.read()


def main():
    args = argparse.ArgumentParser()
    args.add_argument("--pebble", required=True)
    args.add_argument("--challtestsrv", required=True)
    args.add_argument("--renewal", action="store_true")
    opts = args.parse_args()
    binary = subprocess.check_output(["cabal", "list-bin", "agents-exe"], cwd=REPO, text=True).strip()
    os.umask(0o022)
    work = tempfile.mkdtemp(prefix="agents-acme-e2e-")
    ca = certificates(work)
    api, management, dns, dns_management, https_port, http_port = (free_port() for _ in range(6))

    with open(os.path.join(work, "pebble.json"), "w") as f:
        json.dump({"pebble": {
            "listenAddress": f"127.0.0.1:{api}", "managementListenAddress": f"127.0.0.1:{management}",
            "certificate": os.path.join(work, "api.pem"), "privateKey": os.path.join(work, "api.key"),
            "httpPort": http_port, "tlsPort": https_port, "ocspResponderURL": "",
            "externalAccountBindingRequired": False, "retryAfter": {"authz": 1, "order": 1},
            "profiles": {"default": {"description": "e2e", "validityPeriod": 180 if opts.renewal else 7776000}},
        }}, f)
    start([opts.challtestsrv, "-dnsserver", f"127.0.0.1:{dns}", "-management", f"127.0.0.1:{dns_management}", "-http01", "", "-https01", "", "-tlsalpn01", "", "-doh", "", "-defaultIPv6", ""], os.path.join(work, "dns.log"))
    start([opts.pebble, "-config", os.path.join(work, "pebble.json"), "-dnsserver", f"127.0.0.1:{dns}", "-strict"], os.path.join(work, "pebble.log"), env={**os.environ, "PEBBLE_VA_NOSLEEP": "1"})

    trusted = ssl.create_default_context(cafile=ca)

    def fetch(url):
        with urllib.request.urlopen(url, context=trusted, timeout=5) as r:
            return r.read().decode()

    roots = eventually("Pebble answers", lambda: fetch(f"https://127.0.0.1:{management}/roots/0"))

    with open(os.path.join(work, "agent.json"), "w") as f:
        json.dump({"tag": "OpenAIAgentDescription", "contents": {
            "slug": "e2e", "apiKeyId": "", "flavor": "OpenAIv1", "modelUrl": "http://127.0.0.1:1", "modelName": "none",
            "announce": "a test agent", "systemPrompt": ["You are a test"], "builtinToolboxes": [], "mcpServers": []}}, f)
    with open(os.path.join(work, "tokens.json"), "w") as f:
        json.dump({"tokens": [{"owner": "alice", "token": TOKEN}]}, f)
    home = os.path.join(work, "home")
    os.mkdir(home)
    env = {**os.environ, "HOME": home, "XDG_CONFIG_HOME": home + "/config", "XDG_DATA_HOME": home + "/data", "XDG_STATE_HOME": home + "/state", "XDG_CACHE_HOME": home + "/cache", "SYSTEM_CERTIFICATE_PATH": ca}

    def serve(name, state, *more):
        os.makedirs(os.path.join(work, "states"), exist_ok=True)
        log = os.path.join(work, name + ".log")
        cmd = [binary, "--agent-file", os.path.join(work, "agent.json"), "serve", "--db", os.path.join(work, "agents.db"), "--port", str(https_port),
               "--auth-tokens", os.path.join(work, "tokens.json"), "--shutdown-grace", "1", "--acme-contact", "admin@example.com",
               "--acme-directory", f"https://127.0.0.1:{api}/dir", "--acme-state-dir", os.path.join(work, "states", state), *more]
        return start(cmd, log, env=env, cwd=work), log

    def certificate_of(log, count, kind="certificate.obtained"):
        eventually(f"{count} {kind}", lambda: len(kinds(log, kind)) >= count)

    os.mkdir(os.path.join(work, "states"), 0o700)
    threading.Thread(target=watch_modes, args=(os.path.join(work, "states"),), daemon=True).start()

    # tls-alpn-01, two domains
    names = [x for d in DOMAINS for x in ("--acme-domain", d)]
    server, log = serve("alpn", "alpn", *names)
    certificate_of(log, len(DOMAINS))
    serials = {}
    for d in DOMAINS:
        serials[d], status, _ = https_get(https_port, d, "/healthz", roots)
        check(f"tls-alpn-01: a trusted certificate for {d}", status == 200, status)
    _, status, _ = https_get(https_port, DOMAINS[0], "/v1/agents", roots)
    check("no token: 401", status == 401, status)
    _, status, _ = https_get(https_port, DOMAINS[0], "/v1/agents", roots, {"Authorization": f"Bearer {TOKEN}"})
    check("a token: 200", status == 200, status)
    status, _, body = http_get(https_port, DOMAINS[0], "/healthz")
    check("plain HTTP on the HTTPS port is refused", status >= 400 and b'"ok"' not in body, (status, body))
    check("it stops on SIGTERM", stop(server) == 0, server.returncode)

    # the same state again
    server, log = serve("again", "alpn", *names)
    certificate_of(log, len(DOMAINS), "certificate.loaded")
    check("a restart serves the stored certificates", all(https_get(https_port, d, "/healthz", roots)[0] == serials[d] for d in DOMAINS))
    check("and orders none", not kinds(log, "certificate.requested"))
    stop(server)

    # http-01
    d = DOMAINS[0]
    server, log = serve("http", "http", "--acme-domain", d, "--acme-challenge", "http-01", "--acme-http-port", str(http_port))
    eventually("the plain HTTP port", lambda: http_get(http_port, d, "/"))
    for path in ["/", "/healthz", "/v1/agents", "/openapi.json", "/mcp/e2e"]:
        for method in ["GET", "POST"]:
            got = http_get(http_port, d, path, method)
            check(f"the plain HTTP port redirects {method} {path}", got[:2] == (308, f"https://{d}{path}") and not got[2], got)
    check("and has nothing for another host", http_get(http_port, "localhost", "/healthz")[0] == 404)
    certificate_of(log, 1)
    first, status, _ = https_get(https_port, d, "/healthz", roots)
    check("http-01: a trusted certificate", status == 200, status)
    if opts.renewal:
        eventually("the renewal", lambda: len(kinds(log, "certificate.obtained")) >= 2, 170)
        second, status, _ = https_get(https_port, d, "/healthz", roots)
        check("a renewed certificate is served without a restart", status == 200 and second != first, (first, second))
    stop(server)

    # a name Pebble cannot validate: nothing answers on its http-01 port
    server, log = serve("refused", "refused", "--acme-domain", d, "--acme-challenge", "http-01", "--acme-http-port", str(free_port()))
    certificate_of(log, 1, "certificate.failed")
    failed = kinds(log, "certificate.failed")[0]
    print("[acme-e2e]      the reason logged:", failed["reason"])
    check("a refused order leaves the server running", server.poll() is None)
    status, _, body = http_get(https_port, d, "/healthz")
    check("without plain HTTP", status >= 400 and b'"ok"' not in body, (status, body))
    stop(server)

    check("no private file was ever open to others", not wide, wide)
    secrets = []
    for parent, _, files in os.walk(os.path.join(work, "states")):
        for f in files:
            path = os.path.join(parent, f)
            if f == "key.pem":
                secrets += [line[:30] for line in open(path) if len(line) > 40]
            elif f == "account.jwk":
                check(f"{f} is 0600", stat.S_IMODE(os.stat(path).st_mode) == 0o600)
                jwk = json.load(open(path))
                secrets += [jwk[k][:30] for k in ("d", "p", "q", "dp", "dq", "qi")]
    logs = "".join(open(os.path.join(work, n + ".log"), errors="replace").read() for n in ("alpn", "again", "http", "refused"))
    check("no private key is in the logs", secrets and not any(s in logs for s in secrets))
    print("[acme-e2e] all good; files in", work)


try:
    main()
finally:
    for p in reversed(processes):
        stop(p)
