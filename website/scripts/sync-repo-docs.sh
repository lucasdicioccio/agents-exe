#!/usr/bin/env bash
# Regenerates the mirrored pages of website/src from the repository:
#
#   documentation/<name>.md     -> website/src/docs-<name>.cmark
#   todos/<name>.md             -> website/src/specs-<name>.cmark
#   README.md's command reference -> website/src/commands.cmark
#   the specs' Status: lines    -> website/src/specs.cmark  (one line per spec)
#   test/tui-snapshots/png/<name>.png -> website/src/tui-<name>.png
#     (the screenshots of the agents-tui-e2e suite, published as /images/tui-<name>.png)
#
# so the site never needs hand-copying when a doc changes. Everything this
# writes is mechanical output, not a source of truth: gitignored (see
# .gitignore) and regenerated fresh each run, including the "generated" date.
# docs/ is what GitHub Pages serves: publish.sh runs this, then produces there.
set -euo pipefail
cd "$(dirname "$0")/../.."  # repo root

OUT=website/src
# the output skeleton `kitchen-sink produce` writes into and does not create
mkdir -p website/www/{audios,css,docs,gen/images,gen/out,hashtags,images,js,json,raw,text,topics,videos}
MIRROR="python3 website/scripts/mirror.py"
GITHUB="https://github.com/lucasdicioccio/agents-exe/blob/main"
DATE="$(date -u +%Y-%m-%dT%H:%M:%SZ)"

title_of() { sed -n '1s/^# //p' "$1"; }

# the sentence after "# Title": the first non-empty paragraph, joined
summary_of() {
  awk 'NR>1 && NF {print; next} NR>1 && !NF && seen {exit} {if (NR>1 && NF) seen=1}' "$1" \
    | tr '\n' ' ' | sed -e 's/  */ /g' -e 's/ $//' | cut -c1-240
}

status_of() {
  local s
  s="$(grep -m1 -i '^status:' "$1" | sed 's/^[Ss]tatus: *//' | cut -c1-240 || true)"
  printf '%s' "${s:-no status line yet}"
}

# documentation/: the guides and references
# Diagrams (website/src/*.dot, rendered by kitchen-sink with graphviz) shown
# under the title of the page they explain, as "name.dot|caption".
figure_of() {
  case "$1" in
    architecture) echo "architecture-layers.dot|The layers: interfaces on top, the session runner and OS model, the agent tree, and the foundation they share." ;;
    sessions) echo "session-lifecycle.dot|The statuses of a session and what moves it from one to the next." ;;
    async-tool-calls) echo "async-tool-call.dot|One tool call in asynchronous mode: a placeholder while it runs, a notice when it finishes." ;;
    agents-server) echo "server-overview.dot|The standalone server: clients reach one session runner through the HTTP API." ;;
    session-sandboxes) echo "session-sandbox.dot|The states of a session's sandbox and the session steps that move it: an idle snapshot, a restore, a lost container." ;;
    tools) echo "agent-tree.dot|What an agent can call: helper agents, executable tools, MCP servers and OpenAPI operations all reach the model as functions." ;;
    *) echo "" ;;
  esac
}
# Where a guide sits on the site: "group order" (sidebar group, position).
# The groups, in sidebar order: Start here (<100: docs.cmark,
# getting-started.cmark), Articles (1xx, hand-written), How-tos (2xx),
# Reference (3xx), Log (5xx, hand-written), Developer notes (7xx), Design
# specs (8xx: specs.cmark). An underscore in a group name stands for a space.
doc_place() {
  case "$1" in
    durable-workflows-howto) echo "How-tos 210" ;;
    ITERATIVE-WORKFLOW) echo "How-tos 220" ;;
    web-summarizer) echo "How-tos 230" ;;
    cli-commands) echo "Reference 310" ;;
    advanced-configuration) echo "Reference 315" ;;
    agents-server) echo "Reference 320" ;;
    tui) echo "Reference 325" ;;
    sessions) echo "Reference 330" ;;
    async-tool-calls) echo "Reference 335" ;;
    session-sandboxes) echo "Reference 340" ;;
    tools) echo "Reference 345" ;;
    binary-tool) echo "Reference 350" ;;
    parameters-and-bindings) echo "Reference 355" ;;
    agent-templates) echo "Reference 360" ;;
    mcp) echo "Reference 365" ;;
    budgets) echo "Reference 370" ;;
    file-loader) echo "Reference 375" ;;
    internal-tool-mapping) echo "Reference 380" ;;
    architecture) echo "Reference 385" ;;
    OS-API) echo "Reference 390" ;;
    export-import) echo "Reference 395" ;;
    README) echo "Developer_notes 710" ;;
    AI-CONTEXT) echo "Developer_notes 720" ;;
    ai-assistant-guidelines) echo "Developer_notes 730" ;;
    MIGRATION-GUIDE) echo "Developer_notes 740" ;;
    MIGRATION-OS) echo "Developer_notes 750" ;;
    CHANGELOG-OS-MIGRATION) echo "Developer_notes 760" ;;
    sqq-flow) echo "Developer_notes 770" ;;
    sqq-dag) echo "Developer_notes 780" ;;
    *) echo "Reference 399" ;;
  esac
}
for src in documentation/*.md; do
  name="$(basename "$src" .md)"
  fig="$(figure_of "$name")"
  read -r group order <<<"$(doc_place "$name")"
  $MIRROR --kind docs ${fig:+--figure "$fig"} --source "$src" --title "$(title_of "$src")" --topic docs \
    --keywords "guide, documentation" --group "${group//_/ }" --order "$order" --summary "$(summary_of "$src")" \
    --github "$GITHUB/$src" --date "$DATE" > "$OUT/docs-$name.cmark"
done

# todos/: the specs (design documents and their progress notes), most headed by a Status: line
for src in todos/*.md; do
  name="$(basename "$src" .md)"
  $MIRROR --kind specs --source "$src" --title "$(title_of "$src")" --topic specs \
    --keywords "spec, design" --summary "Status: $(status_of "$src")" \
    --github "$GITHUB/$src" --date "$DATE" > "$OUT/specs-$name.cmark"
done

# The TUI screenshots: the PNGs the agents-tui-e2e suite renders, which
# documentation/tui.md shows (mirror.py points those links at /images/tui-*)
# and the landing page too. Copies, so that the site serves its own images.
rm -f "$OUT"/tui-*.png
for src in test/tui-snapshots/png/*.png; do
  cp "$src" "$OUT/tui-$(basename "$src")"
done

# README's command reference, as one page
# Every command `agents-exe --help` lists, for the links to their exact help texts.
HELP_COMMANDS="check init config new paths run tui serve spectate mcp-server session session-print session-edit \
  session-index session-search budget describe describe-tool tool-call check-tool-call list-tool-calls \
  replay-tool-call echo-prompt spec cowsay"
$MIRROR --kind readme-section --source README.md --title "Command reference" \
  --topic reference --keywords "cli, commands, options, check, init, tui, run, serve, mcp-server" \
  --summary "The global options and every agents-exe command, as the README lists them." \
  --group "Reference" --order 305 \
  --github "$GITHUB/README.md" --date "$DATE" \
  --section-from "## Command Reference" --section-to "## Using as a Tool" \
  --intro "# Command reference

The exact help text of each command, as printed by the binary this site was
produced with: [agents-exe --help](/gen/out/commands.cmark__help-agents-exe.txt), $(for c in $HELP_COMMANDS; do printf '[%s](/gen/out/commands.cmark__help-%s.txt), ' "$c" "$c"; done | sed 's/, $//')." > "$OUT/commands.cmark"

# The command reference's help texts are produced by the binary itself at
# `kitchen-sink produce` time (generator sections, published under
# /gen/out/commands.cmark__<target>), so they cannot drift from the code.
# Needs agents-exe on the PATH. The first line the binary prints ("hi") is dropped.
{
  printf '\n=generator:cmd.json\n{"cmd":"sh"\n,"args":["-c","agents-exe --help 2>&1 | sed 1d"]\n,"target":"help-agents-exe.txt"\n}\n'
  for c in $HELP_COMMANDS; do
    printf '\n=generator:cmd.json\n{"cmd":"sh"\n,"args":["-c","agents-exe %s --help 2>&1"]\n,"target":"help-%s.txt"\n}\n' "$c" "$c"
  done
} >> "$OUT/commands.cmark"

# the specs index: title, status, link, one entry per spec
{
  cat <<EOF
=base:build-info.json
{"layout":"documentation"
,"publicationStatus":"Public"
,"group":"Design specs"
,"order":800
}

=base:preamble.json
{"author": "Lucas DiCioccio"
,"date": "$DATE"
,"title": "Specs"
}

=base:topic.json
{"topics":["specs"]
,"keywords":["design", "roadmap", "status"]
}

=base:social.json
{"twitter": "lucasdicioccio"
,"linkedin": "lucasdicioccio"
,"github": "lucasdicioccio"
,"mastodon": "https://fosstodon.org/@lucasdicioccio"
}

=base:summary.cmark
The design documents under todos/, each headed by a Status line saying what of it has shipped.

=base:main-content.cmark

# Specs

The \`todos/\` directory holds the design documents behind the larger
features (durable workflows, asynchronous tool calls, the session mailbox,
partial application of tool arguments, the standalone server) and their
progress notes. Most start with a **Status** line saying what of it has
shipped, which is reproduced here. These pages are generated from the
[agents-exe repository]($GITHUB/../tree/main/todos): the repository is the
canonical source, and may be ahead of what is published here.

EOF
  for src in todos/*.md; do
    name="$(basename "$src" .md)"
    printf -- '- [**%s**](/specs-%s.html), *Status:* %s\n' "$(title_of "$src")" "$name" "$(status_of "$src")"
  done
  cat <<'EOF'

=base:main-css.tramaj-json
{ "format": "css"
, "contents":
  [ ""
  , "@import \"`$ctx.pathPrefix`/css/dev.css\";"
  , "@import \"`$ctx.pathPrefix`/css/colors.css\";"
  , "@import \"`$ctx.pathPrefix`/css/article.css\";"
  , "@import \"`$ctx.pathPrefix`/css/navigation.css\";"
  , "@import \"`$ctx.pathPrefix`/css/documentation.css\";"
  ]
}
EOF
} > "$OUT/specs.cmark"

echo "synced $(ls $OUT/docs-*.cmark | wc -l) docs, $(ls $OUT/specs-*.cmark | wc -l) specs, $(ls $OUT/tui-*.png | wc -l) TUI screenshots, commands.cmark, specs.cmark"
