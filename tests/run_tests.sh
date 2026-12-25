#!/usr/bin/env bash
set -u

BIN="${BIN:-./rawhaskell-bin}"
DIR="$(cd "$(dirname "$0")" && pwd)"
ROOT="$DIR/.."
PASS=0
FAIL=0

for t in "$DIR"/cases/*.rhs; do
  name="$(basename "$t" .rhs)"
  expected="$DIR/cases/$name.out"
  actual="$(timeout 90 "$BIN" "$t" 2>&1)"
  if [ ! -f "$expected" ]; then
    echo "SKIP $name (no expected output)"
    continue
  fi
  if [ "$actual" = "$(cat "$expected")" ]; then
    echo "PASS $name"
    PASS=$((PASS + 1))
  else
    echo "FAIL $name"
    echo "--- expected"
    cat "$expected"
    echo "--- actual"
    echo "$actual"
    FAIL=$((FAIL + 1))
  fi
done

echo
echo "$PASS passed, $FAIL failed"
[ "$FAIL" -eq 0 ]