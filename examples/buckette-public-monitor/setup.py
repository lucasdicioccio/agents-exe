#!/usr/bin/env python3
"""Sets up (or brings up to date) the public monitor of the agents-exe dev fleet.

    python3 examples/buckette-public-monitor/setup.py [--env FILE] [--extra-root BUCKET]...
            [--update-page]

Idempotent: every run converges the tenant on what this directory says.

1. The fleet bucket ("agents-exe dev fleet (public example)"), found again by
   its creation idempotency key: `turns` and `usd` count (Reporting), `tokens`
   is a daily allowance (Locking, refilled at 00:00 UTC), with a reservation
   policy and two classes (`interactive`, the default, and `batch`, which
   keeps off the last 500 000 tokens of the day).
2. The dashboard document `agents-exe-dev-fleet`, from dashboard.json (with
   now.tramaj in its Template widget).
3. The publication "agents-exe docs: dev fleet monitor" of that dashboard,
   over the fleet bucket and each --extra-root: its key (bp_...) is public by
   design, and so is the core address the page reads from. Both are written
   to publication.json, which is committed.
4. With --update-page, the embed snippet of website/src/budget-monitor.cmark
   is rewritten from publication.json.

The admin key comes from the env file (default
~/.config/agents-exe/buckette-dev.env: BUCKETTE_ENDPOINT, BUCKETTE_API_KEY,
BUCKETTE_EXPIRES_AT) or from the same names in the environment. It is never
printed. When there is no key, or it has expired, the script says so and
exits 0 without touching anything.
"""
import argparse
import datetime
import json
import os
import re
import sys
import urllib.error
import urllib.request

HERE = os.path.dirname(os.path.abspath(__file__))
REPO = os.path.dirname(os.path.dirname(HERE))
PAGE = os.path.join(REPO, "website", "src", "budget-monitor.cmark")

FLEET_IDEMPOTENCY_KEY = "agents-exe-dev-fleet-public-example-v1"
DASHBOARD_SLUG = "agents-exe-dev-fleet"
PUBLICATION_LABEL = "agents-exe docs: dev fleet monitor"

FLEET_BUCKET = {
    "cbrResources": {
        "tokens": {"raCurrent": 2000000, "raMaximum": 2000000, "raReserved": 0, "raUnit": "tok", "raMode": "Locking"},
        "turns": {"raCurrent": 0, "raMaximum": None, "raReserved": 0, "raUnit": "turn", "raMode": "Reporting"},
        "usd": {"raCurrent": 0, "raMaximum": None, "raReserved": 0, "raUnit": "usd", "raMode": "Reporting"},
    },
    "cbrMetadata": {
        "buckette/bucket-title": "agents-exe dev fleet (public example)",
        "buckette/labels": ["agents-exe", "env:dev", "public"],
        "buckette/description": "What the agents-exe development fleet spends: one turn, its tokens and its estimated cost per completion. Shown publicly on the agents-exe website.",
        "buckette/link-url": "https://lucasdicioccio.github.io/agents-exe/budget-monitor.html",
        "buckette/breakdown-keys": ["agent", "model"],
    },
    "cbrReservationPolicy": {"default_ttl_seconds": 900, "max_ttl_seconds": 3600},
    "cbrIdempotencyKey": FLEET_IDEMPOTENCY_KEY,
}

CLASS_CONFIG = {
    "classes": {
        "interactive": {},
        "batch": {"tokens": {"floor": 500000, "release": "linear"}},
    },
    "default_class": "interactive",
}

REPLENISH_CONFIG = {
    "rcSchedule": {"tag": "Daily", "at": "00:00", "zone": "UTC"},
    "rcAmounts": {"tokens": 2000000},
    "rcCarryover": "CarryoverNone",
    "rcOverflow": "OverflowDiscard",
}


def say(msg):
    print(msg, file=sys.stderr)


def load_env(path):
    env = {}
    if os.path.exists(path):
        for line in open(path):
            line = line.strip()
            if not line or line.startswith("#") or "=" not in line:
                continue
            k, v = line.split("=", 1)
            env[k.replace("export ", "", 1).strip()] = v.strip().strip('"').strip("'")
    for k in ("BUCKETTE_ENDPOINT", "BUCKETTE_API_KEY", "BUCKETTE_EXPIRES_AT"):
        if os.environ.get(k):
            env[k] = os.environ[k]
    return env


def expired(stamp):
    if not stamp:
        return False
    try:
        t = datetime.datetime.fromisoformat(stamp.replace("Z", "+00:00"))
    except ValueError:
        return False
    if t.tzinfo is None:
        t = t.replace(tzinfo=datetime.timezone.utc)
    return t <= datetime.datetime.now(datetime.timezone.utc)


class Core:
    def __init__(self, endpoint, key):
        self.endpoint = endpoint.rstrip("/")
        self.key = key

    def call(self, method, path, body=None, ok=(200, 201)):
        data = json.dumps(body).encode() if body is not None else None
        req = urllib.request.Request(self.endpoint + path, data=data, method=method)
        req.add_header("Authorization", "Bearer " + self.key)
        if data is not None:
            req.add_header("Content-Type", "application/json")
        try:
            with urllib.request.urlopen(req, timeout=30) as r:
                status, text = r.status, r.read().decode()
        except urllib.error.HTTPError as e:
            status, text = e.code, e.read().decode()
        text = text.replace(self.key, "<key>")
        if status not in ok:
            raise SystemExit(f"{method} {path}: {status} {text[:400]}")
        return json.loads(text) if text.strip() else None


def dashboard_definition():
    doc = json.load(open(os.path.join(HERE, "dashboard.json")))
    for w in doc["widgets"]:
        c = w["kind"].get("contents")
        if isinstance(c, str):
            m = re.fullmatch(r"@TEMPLATE:(.+)@", c)
            if m:
                w["kind"]["contents"] = open(os.path.join(HERE, m.group(1))).read().strip()
    return doc


def ensure_fleet(core):
    b = core.call("POST", "/buckets", FLEET_BUCKET)
    bid = b["bucketId"]
    core.call("PATCH", f"/buckets/{bid}", {"pbrReservationPolicy": FLEET_BUCKET["cbrReservationPolicy"]})
    core.call("PUT", f"/buckets/{bid}/replenish-config", REPLENISH_CONFIG)
    # after the schedule: a floor released over the period needs a period
    core.call("PUT", f"/buckets/{bid}/class-config", CLASS_CONFIG)
    say(f"fleet bucket: {bid}")
    return bid


def ensure_dashboard(core):
    definition = dashboard_definition()
    current = core.call("GET", f"/dashboards/{DASHBOARD_SLUG}", ok=(200, 404))
    version = current.get("dbVersion", 0) if current and "dbVersion" in current else 0
    if version and current.get("dbDefinition") == definition:
        say(f"dashboard {DASHBOARD_SLUG}: unchanged (version {version})")
        return
    d = core.call("PUT", f"/dashboards/{DASHBOARD_SLUG}",
                  {"dbpDefinition": definition, "dbpExpectedVersion": version, "dbpVisibility": "tenant"})
    say(f"dashboard {DASHBOARD_SLUG}: version {d['dbVersion']}")


def ensure_publication(core, roots):
    pubs = core.call("GET", "/embed-publications")
    live = [p for p in pubs if p.get("epbLabel") == PUBLICATION_LABEL and p.get("epbStatus") == "live"]
    if live:
        p = live[0]
        if sorted(p.get("epbBucketIds") or []) != sorted(roots):
            p = core.call("PATCH", f"/embed-publications/{p['epbId']}", {"epuBucketIds": roots})
            say(f"publication {p['epbId']}: roots updated")
        else:
            say(f"publication {p['epbId']}: unchanged")
    else:
        p = core.call("POST", "/embed-publications", {
            "eprLabel": PUBLICATION_LABEL, "eprDashboard": DASHBOARD_SLUG,
            "eprBucketIds": roots, "eprIncludeEvents": False})
        say(f"publication {p['epbId']}: created")
    return p


def snippet(pub):
    core, key = pub["core"], pub["publication"]
    return "\n".join([
        '<div id="agents-exe-dev-fleet"></div>',
        '<script src="https://embed.buckette.co/embed/v1/loader.js"></script>',
        "<script>",
        '  Buckette.embed(document.getElementById("agents-exe-dev-fleet"), {',
        f'    core: "{core}",',
        f'    publication: "{key}",',
        '    theme: "auto"',
        "  });",
        "</script>",
    ])


def update_page(pub):
    text = open(PAGE).read()
    begin, end = "<!-- embed:begin -->", "<!-- embed:end -->"
    new = re.sub(re.escape(begin) + r".*?" + re.escape(end),
                 lambda _: begin + "\n" + snippet(pub) + "\n" + end, text, flags=re.S)
    open(PAGE, "w").write(new)
    say(f"embed snippet written to {os.path.relpath(PAGE, REPO)}")


def main():
    ap = argparse.ArgumentParser(description=__doc__.split("\n")[0])
    ap.add_argument("--env", default=os.path.expanduser("~/.config/agents-exe/buckette-dev.env"))
    ap.add_argument("--extra-root", action="append", default=[], help="another bucket the publication shows")
    ap.add_argument("--update-page", action="store_true", help="rewrite the site page's embed snippet")
    a = ap.parse_args()

    env = load_env(a.env)
    if not env.get("BUCKETTE_ENDPOINT") or not env.get("BUCKETTE_API_KEY"):
        say(f"skipped: no buckette tenant ({a.env} is missing or incomplete)")
        return
    if expired(env.get("BUCKETTE_EXPIRES_AT")):
        say("skipped: the buckette key has expired (BUCKETTE_EXPIRES_AT)")
        return

    core = Core(env["BUCKETTE_ENDPOINT"], env["BUCKETTE_API_KEY"])
    fleet = ensure_fleet(core)
    ensure_dashboard(core)
    roots = [fleet] + [r for r in a.extra_root if r != fleet]
    p = ensure_publication(core, roots)
    pub = {
        "core": core.endpoint,
        "publication": p["epbKey"],
        "publicationId": p["epbId"],
        "dashboard": DASHBOARD_SLUG,
        "buckets": roots,
    }
    with open(os.path.join(HERE, "publication.json"), "w") as f:
        json.dump(pub, f, indent=2)
        f.write("\n")
    say("public values written to examples/buckette-public-monitor/publication.json")
    if a.update_page:
        update_page(pub)


if __name__ == "__main__":
    main()
