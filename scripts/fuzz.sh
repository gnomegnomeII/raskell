#!/usr/bin/env bash
# Differential fuzzer driver for Raskell (VM vs native compiler vs optimizer).
# Builds the scratch binary on demand (pgrep-guarded, one build at a time, -O0),
# then forwards all arguments to it.
set -eu

ROOT="$(cd "$(dirname "$0")/.." && pwd)"
W="/data/data/com.termux/files/usr/tmp/opencode/w3f"
BIN="$W/rhfuzz"

guard_build() {
  if [ ! -x "$BIN" ]; then
    mkdir -p "$W/out"
    tries=0
    while [ "$tries" -lt 10 ]; do
      n="$(pgrep -c ghc 2>/dev/null || true)"
      if [ "${n:-0}" = "0" ] || [ -z "${n:-}" ]; then
        break
      fi
      echo "fuzz.sh: ghc running ($n), sleeping 30s (try $tries)" >&2
      sleep 30
      tries=$((tries + 1))
    done
    (cd "$ROOT" && ghc -O0 -isrc -outputdir "$W/out" -o "$BIN" src/Fuzz/Driver.hs)
  fi
}

guard_build
exec "$BIN" "$@"