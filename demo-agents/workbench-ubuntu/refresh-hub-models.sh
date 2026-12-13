#!/usr/bin/env bash
# Refresh the model list of workbench-hub.tramaj from the llm-lab gateway, so the
# New chat select offers the chat models the gateway serves today.
#
#   demo-agents/workbench-ubuntu/refresh-hub-models.sh               # rewrite the list
#   demo-agents/workbench-ubuntu/refresh-hub-models.sh --write-keys  # also write hub-keys.json
#
# Then restart `serve`: templates are evaluated when the server loads them.
#
# Env:
#   GATEWAY             default http://localhost:8000
#   LITELLM_MASTER_KEY  the gateway key; default: read from $LLM_LAB_ENV
#   LLM_LAB_ENV         default ~/llm-lab/env/local.env
#   EXCLUDE             space-separated model names to leave out
#                       (default: the gateway's task aliases "moderate route spam-detect")
set -euo pipefail

HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
TEMPLATE="$HERE/workbench-hub.tramaj"
KEYS_OUT="$HERE/hub-keys.json"
GATEWAY="${GATEWAY:-http://localhost:8000}"
ENV_FILE="${LLM_LAB_ENV:-$HOME/llm-lab/env/local.env}"
EXCLUDE="${EXCLUDE:-moderate route spam-detect}"

key="${LITELLM_MASTER_KEY:-}"
if [[ -z "$key" && -f "$ENV_FILE" ]]; then
    key="$(grep -E '^LITELLM_MASTER_KEY=' "$ENV_FILE" | tail -1 | cut -d= -f2- | tr -d "\"'")"
fi
[[ -n "$key" ]] || { echo "no gateway key: set LITELLM_MASTER_KEY or LLM_LAB_ENV" >&2; exit 1; }

# Chat models only: embeddings, transcription and image models have another mode.
models="$(curl -fsS --max-time 10 "$GATEWAY/model/info" -H "Authorization: Bearer $key" \
    | jq -r --arg ex "$EXCLUDE" '
        ($ex | split(" ") | map(select(length > 0))) as $skip
        | [.data[] | select((.model_info.mode // "chat") == "chat") | .model_name]
        | unique | map(select(. as $m | $skip | index($m) | not)) | .[]')"
[[ -n "$models" ]] || { echo "the gateway lists no chat model; template left unchanged" >&2; exit 1; }

# The tramaj list, one quoted name per line.
block="$(printf '%s\n' "$models" | jq -R . | awk 'NR==1{printf "@models=[\n  %s", $0; next} {printf ",\n  %s", $0} END{print "]"}')"

tmp="$(mktemp)"
BLOCK="$block" awk '
    /^-- BEGIN hub models/ { print; print ENVIRON["BLOCK"]; skipping=1; next }
    /^-- END hub models/   { skipping=0 }
    !skipping              { print }
' "$TEMPLATE" > "$tmp"
grep -q '^-- END hub models' "$tmp" || { rm -f "$tmp"; echo "markers not found in $TEMPLATE" >&2; exit 1; }
mv "$tmp" "$TEMPLATE"
echo "workbench-hub.tramaj now offers:"; printf '  %s\n' $models

if [[ "${1:-}" == "--write-keys" ]]; then
    umask 077
    jq -n --arg k "$key" '{keys: [{id: "llm-lab-gateway", value: $k}, {id: "ollama", value: "unused-by-ollama"}]}' > "$KEYS_OUT"
    echo "wrote $KEYS_OUT (mode 600, gitignored)"
fi
