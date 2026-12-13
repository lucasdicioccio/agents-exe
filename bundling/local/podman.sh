#!/usr/bin/env bash
# Build, test and run `agents-exe serve` from this checkout in podman (Ubuntu 24.04).
#
#   bundling/local/podman.sh build   # build the runtime image agents-exe:local
#   bundling/local/podman.sh test    # build the build stage, run `cabal test all` in it
#   bundling/local/podman.sh run     # serve on http://127.0.0.1:8080 (Ctrl-C to stop)
#   bundling/local/podman.sh smoke   # start detached, hit /healthz + /openapi.json + one session, stop
#
# Env: PORT (default 8080), IMAGE (default agents-exe:local).
set -euo pipefail

HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
ROOT="$(cd "$HERE/../.." && pwd)"
IMAGE="${IMAGE:-agents-exe:local}"
BUILD_IMAGE="${IMAGE%:*}-build:${IMAGE##*:}"
PORT="${PORT:-8080}"
NAME="agents-exe-serve"
CONFIG="$HERE/config"
DATA="$HERE/data"

build_target() { # target tag
    podman build --ignorefile "$HERE/containerignore" -f "$HERE/Containerfile" \
        --target "$1" -t "$2" "$ROOT"
}

ensure_token() {
    if [[ ! -f "$CONFIG/tokens.json" ]]; then
        local tok; tok="$(openssl rand -hex 24)"
        printf '{"tokens": [{"owner": "local", "token": "%s"}]}\n' "$tok" > "$CONFIG/tokens.json"
        chmod 600 "$CONFIG/tokens.json"
    fi
    sed -E 's/.*"token": "([^"]+)".*/\1/' "$CONFIG/tokens.json"
}

mkdir -p "$DATA"
RUN_ARGS=(--name "$NAME" --rm -p "127.0.0.1:$PORT:8080"
          -v "$CONFIG:/config:ro" -v "$DATA:/data" "$IMAGE")

case "${1:-}" in
    build) build_target runtime "$IMAGE" ;;
    test)
        build_target build "$BUILD_IMAGE"
        # postgres tests skip themselves without pg_config/initdb; tui-e2e is off by default.
        podman run --rm "$BUILD_IMAGE" cabal test all -j --test-show-details=direct
        ;;
    run)
        tok="$(ensure_token)"
        echo "Open http://127.0.0.1:$PORT/ and paste this bearer token: $tok"
        podman run -it "${RUN_ARGS[@]}"
        ;;
    smoke)
        tok="$(ensure_token)"
        podman run -d "${RUN_ARGS[@]}" >/dev/null
        trap 'podman stop -t 5 "$NAME" >/dev/null 2>&1 || true' EXIT
        base="http://127.0.0.1:$PORT"
        for _ in $(seq 1 30); do curl -fsS "$base/healthz" >/dev/null 2>&1 && break; sleep 1; done
        echo "== /healthz";       curl -fsS "$base/healthz"; echo
        echo "== /openapi.json";  curl -fsS "$base/openapi.json" | jq -r '.paths | keys[]' | head -20
        echo "== / (chat page)";  curl -fsS -o /dev/null -w '%{http_code}\n' "$base/"
        echo "== unauthenticated /v1/sessions (expect 401)"
        curl -sS -o /dev/null -w '%{http_code}\n' "$base/v1/sessions"
        echo "== authenticated /v1/sessions"
        curl -fsS -H "Authorization: Bearer $tok" "$base/v1/sessions"; echo
        echo "== container logs"; podman logs "$NAME" 2>&1 | tail -20
        ;;
    *) sed -n '2,10p' "$0"; exit 2 ;;
esac
