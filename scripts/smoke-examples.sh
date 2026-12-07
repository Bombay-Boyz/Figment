#!/usr/bin/env bash
# Runs each example service for real and checks what a client sees:
# the greeting, the bearer-token gate on /_figment, that provenance never
# contains the secret, and that SIGHUP reloads an edited file.
#
#   bash scripts/smoke-examples.sh        (from the repository root, after
#                                          building the examples)
set -euo pipefail

PROJECT=--project-file=cabal.ecosystem.project
CONFIG=$(mktemp -d)/example.toml
cp examples/warp-example/example.toml "$CONFIG"
TOKEN=change-me
pid=

cleanup() { [ -n "$pid" ] && kill "$pid" 2>/dev/null || true; }
trap cleanup EXIT

wait_for() {
  for _ in $(seq 1 50); do
    curl -sf "http://localhost:8080/hello" >/dev/null 2>&1 && return 0
    sleep 0.2
  done
  echo "the service did not start" >&2
  return 1
}

code() { curl -s -o /dev/null -w '%{http_code}' "$@"; }

# Fetch into a variable first: `curl | grep -q` can fail under pipefail when
# grep exits before curl has finished writing.
hello() { curl -sf http://localhost:8080/hello || true; }
authed() { curl -sf -H "Authorization: Bearer $TOKEN" "$@"; }
expect() { # expect WHAT TEXT
  if [[ "$2" != *"$1"* ]]; then
    echo "expected \"$1\" in: $2" >&2
    exit 1
  fi
}

check() {
  local name=$1
  local exe
  exe=$(cabal list-bin "exe:$name" $PROJECT)
  echo "== $name"
  "$exe" "$CONFIG" &
  pid=$!
  wait_for

  expect 'Hello, world!' "$(hello)"
  [ "$(code http://localhost:8080/_figment/status)" = 403 ]
  [ "$(code -H "Authorization: Bearer $TOKEN" http://localhost:8080/_figment/status)" = 200 ]

  sources=$(authed http://localhost:8080/_figment/sources)
  expect greeting "$sources"
  if [[ "$sources" == *"$TOKEN"* ]]; then
    echo "the secret appears in /_figment/sources" >&2
    exit 1
  fi

  expect '"greeting"' "$(authed http://localhost:8080/_figment/schema)"

  # Edit the file, reload with a signal (Warp example) or over HTTP (both).
  sed -i 's/^greeting = .*/greeting = "again"/' "$CONFIG"
  authed -X POST http://localhost:8080/_figment/reload >/dev/null
  expect 'Hello, again!' "$(hello)"

  # A broken file is refused and the old configuration keeps serving.
  printf 'greeting = ' > "$CONFIG"
  [ "$(code -X POST -H "Authorization: Bearer $TOKEN" http://localhost:8080/_figment/reload)" != 200 ]
  expect 'Hello, again!' "$(hello)"

  # Repair it, and go back to the original greeting with SIGHUP where supported.
  cp examples/warp-example/example.toml "$CONFIG"
  if [ "$name" = warp-example ]; then
    kill -HUP "$pid"
    for _ in $(seq 1 25); do
      [[ "$(hello)" == *"Hello, world!"* ]] && break
      sleep 0.2
    done
    expect 'Hello, world!' "$(hello)"
  fi

  kill "$pid"
  wait "$pid" 2>/dev/null || true
  pid=
}

check warp-example
check servant-example
echo "examples ok"
