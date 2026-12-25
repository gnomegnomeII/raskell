#!/usr/bin/env bash
# Build iIde, the Raskell terminal IDE, against the in-tree compiler and VM.
set -eu
cd "$(dirname "$0")/.."

if ! command -v ghc >/dev/null 2>&1; then
  echo "ghc not found; install GHC to build iIde" >&2
  exit 1
fi

ghc -O1 -isrc -iapp -o iide app/IIDE/Main.hs -lssl -lcrypto -lsqlite3
echo "built ./iide"
./iide --version
