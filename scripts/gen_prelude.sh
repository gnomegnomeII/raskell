#!/usr/bin/env bash
set -eu
ROOT="$(cd "$(dirname "$0")/.." && pwd)"
TMP=/data/data/com.termux/files/usr/tmp/opencode/gen_prelude
mkdir -p "$TMP"
cat > "$TMP/PreludeDumper.hs" <<'EOF'
module Main where

import Stdlib.Stdlib (preludeSource)

main :: IO ()
main = writeFile "native/native_prelude.rhs" preludeSource
EOF
cd "$ROOT"
ghc -O0 -isrc -outputdir "$TMP/out" -o "$TMP/dumper" "$TMP/PreludeDumper.hs"
"$TMP/dumper"
cd native
xxd -i native_prelude.rhs > prelude_embed.h
echo "regenerated native/prelude_embed.h from preludeSource"