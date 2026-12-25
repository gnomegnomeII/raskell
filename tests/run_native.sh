#!/usr/bin/env bash
# Runs the golden suite through the native C compiler (raskellcc).
# Compiles each case to a host executable and diffs its output against
# the same expected files the VM suite uses.
set -u

DIR="$(cd "$(dirname "$0")" && pwd)"
ROOT="$DIR/.."
CC="${CC:-$ROOT/native/raskellcc}"
OUT="$ROOT/native/out"
PASS=0
FAIL=0

if [ ! -x "$CC" ]; then
  echo "building raskellcc..."
  cc -std=c99 -O2 -Wall -o "$CC" \
    "$ROOT/native/lexer.c" "$ROOT/native/parser.c" \
    "$ROOT/native/codegen.c" "$ROOT/native/main.c" -lm || exit 1
fi

mkdir -p "$OUT"

for t in "$DIR"/cases/*.rhs; do
  name="$(basename "$t" .rhs)"
  expected="$DIR/cases/$name.out"
  if [ ! -f "$expected" ]; then
    continue
  fi
  if timeout 300 "$CC" "$t" -o "$OUT/$name.out" >/dev/null 2>&1 \
     && timeout 30 "$OUT/$name.out" > "$OUT/$name.got" 2>&1; then
    if diff -q "$OUT/$name.got" "$expected" >/dev/null 2>&1; then
      PASS=$((PASS + 1))
    else
      echo "FAIL $name (diff)"
      FAIL=$((FAIL + 1))
    fi
  else
    echo "FAIL $name (build/run)"
    FAIL=$((FAIL + 1))
  fi
done

echo
echo "$PASS passed, $FAIL failed (native)"
[ "$FAIL" -eq 0 ]
