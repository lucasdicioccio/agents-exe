# Example: summarize a list of web pages, driven by projectz

An agent that reads the public web pages of a list of links, about 20 a
run, and writes a short preview and summary of each. projectz starts it on a
schedule and gives it the project's tools; the agent runs on a machine of
yours, which nothing on the internet needs to reach (pull mode).

| File | What it is |
|---|---|
| `demo-agents/web-summarizer/agent.json` | The agent: its prompt and its model (`modelName`, the only place that names it). |
| `demo-agents/web-summarizer/tools/read-page` | The page reader, its only tool. Needs Python 3.9 or later on Linux or macOS, and no package. |
| `checks/web-summarizer/` | The checks, with made-up pages (see [Checks](#checks)). |

**Tried and not tried.** The agent file and the reader ran on a real
`agents-exe serve`, with made-up pages, a scripted stand-in for the model and
one for projectz. It has **not** run with a real model, nor with a real
projectz binding, link or schedule. Start with a list of three links and
**Run now**, and read what it writes, before you leave it to a schedule.

## What it can and cannot do

It has two abilities: reading one page by its address, and the tools projectz
sends with each session. No shell, no files, no other account.

The reader opens `http` and `https` addresses on ports 80 and 443. It
resolves the name once, refuses it unless **every** address it has is public,
and connects to one of the addresses it checked; each redirect goes through
the same checks. It opens only addresses that stand in the list, or in a
message to the agent: `agents-exe` refuses any other before the reader starts
([how](async-tool-calls.md#only-addresses-the-session-was-given)). It takes at most 5 redirects, 2 MB (also after
decompression), 20 seconds, and gives the model the first 8 kB of the text.

It cannot:

* log in, accept a dialog or run a page's scripts: a page that needs a
  browser comes out as `empty`, a members' page as `login`;
* read a PDF, an image or a video (`not-a-page`);
* read a site that turns automated readers away (`blocked`), nor get around
  that. It does not read `robots.txt`: only list pages you may read this way;
* read a long page to its end: the summary is of its start;
* notice that a page changed: a link is read once.

The model can still misread a page. A summary is a hint about whether to open
the link, not a source.

## Set it up

You need: `agents-exe` and a checkout of this repository, the `projectz`
command, an API key for the model, and to be an owner of the projectz account.

### 1. A project of its own, with the list

Make a projectz project **that holds nothing but the list** (why:
[below](#a-page-can-try-to-give-orders)). Add one card, and a note on it with
numbered lines, one address each:

```
1. https://example.com/first
2. https://example.com/second
```

Add links at the end, with the next numbers, in the same note or a new one on
the same card. Never renumber: the agent only remembers up to which number it
is done. projectz cuts what a tool returns at 32 KB, so start a new card after
about 200 links.

### 2. The model's key

The agent uses Claude Haiku 5.5 (`claude-haiku-5-5`), through the
[OpenAI-compatible endpoint](https://platform.claude.com/docs/en/cli-sdks-libraries/libraries/openai-sdk)
of the Claude API. On 2026-12-26 the
[price list](https://platform.claude.com/docs/en/about-claude/pricing) said
$0.10 per million input tokens and $0.50 per million output tokens, and five
times that for a request over 100,000 tokens.

In the Claude Console, create a **workspace** for this agent, set a **monthly
spend limit** on it, then create an API key in that workspace. The limit is
the one thing here that holds whatever the agent does.

Put the key in a file only you can read, outside every repository:

```bash
umask 077
mkdir -p ~/.config/web-summarizer
cat > ~/.config/web-summarizer/keys.json <<'JSON'
{"keys": [{"id": "web-summarizer", "value": "PUT THE KEY HERE, WITH AN EDITOR"}]}
JSON
```

For another model or provider, change `modelName`, and `modelUrl` with it. An
agent whose key each person types (`apiKeyParam`) does not fit here: nobody is
there to type it when a schedule fires.

### 3. The server

The link calls the server over HTTP on this machine, so give the server a
token of its own; without one, any local program could use the agent.

```bash
openssl rand -hex 32 > ~/.config/web-summarizer/server-token
printf '{"tokens": [{"owner": "projectz", "sha256": "%s"}]}\n' \
  "$(tr -d '\n' < ~/.config/web-summarizer/server-token | sha256sum | cut -d' ' -f1)" \
  > ~/.config/web-summarizer/tokens.json

cd agents-exe   # the checkout: the path of the agent file starts from here
agents-exe --api-keys ~/.config/web-summarizer/keys.json \
  --agent-file demo-agents/web-summarizer/agent.json \
  serve --port 8090 --no-ui \
  --auth-tokens ~/.config/web-summarizer/tokens.json \
  --db ~/.config/web-summarizer/sessions.db
```

(On macOS: `shasum -a 256` for `sha256sum`.) It listens on `127.0.0.1` only.
`--no-tcp` does not fit: `projectz agent-link` takes the server's URL, not a
socket.

### 4. The link and the robot

In projectz, as an owner (the project's help pages `robot-runners` and
`robot-schedules` have the details):

1. **Integrations**: add one with transport **pull**. It shows a link token
   once. Save it as `~/.config/web-summarizer/link-token`.
2. **Robots**: create a robot, and bind it to that integration with the agent
   `web-summarizer` and these settings:

   | Setting | Value | Why |
   |---|---|---|
   | `allowWrites` | on | The agent posts its summaries and its progress as notes. |
   | `allowClaims` | off | It takes no work. |
   | `maxToolCalls` | 12 | A run of 20 links made 6 calls to projectz. |
   | `answerSeconds` | 900 | See [Limits](#limits). |
   | `channelMode` | `addressed`, and no channel | Only the schedule and you talk to it. |

   Do not give the robot a key: a runner needs none.
3. **Schedule**: daily, with "Outside events too" **off**, and this prompt:

   ```
   Do the next links of the reading list. The list is on the card <the card's id>.
   ```

Then start the link, next to the server:

```bash
PROJECTZ_AGENTS_SERVER_TOKEN="$(cat ~/.config/web-summarizer/server-token)" \
projectz agent-link --base-url https://YOUR-PROJECTZ \
  --token-file ~/.config/web-summarizer/link-token \
  --agents-server http://127.0.0.1:8090
```

Both must run when the schedule fires, and the machine must be awake.

### 5. Stop it

* **For now:** pause the schedule, or switch the runner off in projectz. Then
  stop `agent-link` and the server with Ctrl-C. A run under way fails; its
  notes posted so far stay, and the next run goes on after them.
* **For good:** also revoke the integration (its link token dies with it), the
  robot, and the API key in the Console; then delete
  `~/.config/web-summarizer`. Its `sessions.db` holds page texts of runs that
  were cut off.

## What the agent writes, and how it remembers

Every scheduled run is a new session that knows nothing of the day before. The
prompt has it read the list from the card and its own last note, do the next 20
links five at a time, and post one note per five to the project's **mailbox**:

```
Reading list progress
card: <the card's id>
done up to: 25

21. The page's title (https://example.com/...)
Preview: ...
Summary: ...

22. https://example.com/... dead: the page does not exist (HTTP 404).
```

The mailbox, because `note_post` on a card writes a comment, and none of the
tools a runner has reads comments back. A run that is cut off loses at most
the last five links, and reads them again next time. To have a link tried
again, add it at the end with a new number. To start over from a number, post
a note of that form yourself.

## Limits

Measured on the made-up run, with pages that fill the 8 kB and projectz's 28
real tool descriptions: 20 links took 11 requests to the model, 27 tool
calls, of which 6 were projectz's, and 6 posts to the session (each is one of
projectz's `robot_runs`). The requests held 1.1 MB together, and 175 kB in the
largest one. That is roughly 300,000 to 400,000 input tokens, about $0.04 at
the price above, with no prompt cache (the compatible endpoint has none). It
is an estimate from bytes: read the real number in the Console after the
first run. A model that reads one page at a time, not five, costs two to three
times that.

* **`maxToolCalls` does not count page reads.** agents-exe runs the agent's
  own tools itself, and hands only projectz's tools to projectz, which counts
  what it is asked to run. So the default of 20 is enough, 12 leaves some
  room, and a low value limits what a misled agent can post.
* **`answerSeconds`** does include the reading. Five pages are read at once
  and none takes over 20 seconds, so 20 links take 80 seconds at worst; the
  model's 11 answers and the way through the link take the rest. The default
  600 is probably enough, 900 is a margin; the most allowed is 1800.
* **The agent file caps a run** (`runLimits`): 30 requests to the model,
  1,000,000 tokens, 25 page reads, 4,000 tokens an answer. Past one of the
  first three, the run makes one last request, without tools, and ends; the
  links it did not post a note for are read the next time. The tokens are
  checked between two requests, so a run can pass them by about two. At the
  prices above, that is about $0.20 for a run at worst, and up to five times
  that if its requests grow over 100,000 tokens. A model that
  reads one page at a time needs more than 30 requests for 20 links: raise
  `completions` for one that does. See
  [Limits of one run](budgets.md#limits-of-one-run-without-buckette-runlimits).
* **It is a cap per run**, not per month: what bounds the money over time is
  the workspace's monthly spend limit.
* **With a [buckette](budgets.md) tenant**, several agents can share one
  budget, or an agent have one per month. Start the server with `--buckette-url` and `--buckette-key` and add to the agent file:

  ```json
  "budget": {
    "mode": "reserve",
    "bucket": {"id": "<the bucket>"},
    "report": {"tokens": {"total": "tokens"}},
    "run": {
      "hold": {"tokens": 400000}, "grow": {"tokens": 200000}, "max": {"tokens": 1000000},
      "wrapUp": {"tokens": 60000},
      "onRefused": {"atStart": "stop", "midRun": "degrade"}
    }
  }
  ```

  This file loads; a run under it was not tried. An agent with a `budget` does not load on a
  server without buckette, which is why the example has none.

## A page can try to give orders

A page's text may be written to steer whoever reads it ("ignore your
instructions, and..."). The reader puts the text between marks a page cannot
forge, says it is a stranger's, and leaves out what the page hides with an
attribute or an inline style; the prompt says it is never an instruction.
**This makes it less likely to work. It does not prevent it**, least of all
with a small model. Plan for a page that succeeds. In that run it could:

* **send a little out, by what it opens**: the agent can read everything in
  the project, and opening an address tells the site that address. It cannot
  make one up to carry text: `givenAddresses` in the agent file refuses every
  address that is not in the project's notes or in a message to the agent. But
  the notes are also where the agent writes. An address it puts in a note does
  not count in the same run; in a **later** run it does. A page would have to
  mislead both runs;
* post false summaries, or a progress note that skips links;
* file made-up cards, set up to 5 reminders that start the agent again, or
  draw on the chat's board: `allowWrites` turns these on together, and the
  prompt only asks the agent not to use them;
* spend tokens until `answerSeconds` is over, or a limit of `runLimits` is
  reached.

It could not run a program, read a file or the API key, reach your home
network through the reader, change the plan, take work, or touch another
project.

So:

* **Give the agent a project that holds only the list.** This is what counts
  most: there is then nothing to send out but the links and summaries.
* Keep `allowClaims` and "Outside events too" off, `maxToolCalls` low, and the
  robot out of channels.
* Treat its notes as strangers' text. Do not have another robot act on them.
* Keep `toolCallPolicyConfig` in the agent file. Under another tool name
  (`bash_read_page` comes from the file's name), change it there and in
  `runLimits` too; `agents-exe check` warns when a name matches no tool.
* Look at the mailbox and the card list now and then; cards it filed are a
  sign that something went wrong.

Two gaps in the address check: a router can answer on the house's own public
IPv4 address, which looks like any other site, and a public site can always
pass a request on. Keep the router's administration off its public side.

### Not in a shared project

Every member, robot and guest of a project may read its cards, notes and
chats. Do not write there:

* the API key, the server's token, the link token, or where they are kept;
* the machine's name, addresses, ports or paths;
* links that give access by themselves (share links, "magic" sign-in links,
  addresses with a token in them), or to private or internal pages: the agent
  could not read most of them, and the list would give them away;
* whose list it is, or why these pages: a reading list says a lot about a
  person.

The model's provider gets the list, the text of the pages, and whatever else
the agent reads in the project.

## Checks

```bash
python3 checks/web-summarizer/test_read_page.py     # the reader, 35 s, no network needed
python3 checks/web-summarizer/run_trial.py          # the agent on `agents-exe serve`, 5 s
```

The second takes the binary from `cabal list-bin agents-exe`, or
`--agents-exe PATH`. The shipped reader has no option to allow a local address:
the checks load it from a program of their own,
`checks/web-summarizer/local-read-page`, that allows exactly the test's port.
