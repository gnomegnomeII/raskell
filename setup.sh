#!/usr/bin/env bash
set -u
cd "$(dirname "$0")"

MODE="build"
for arg in "$@"; do
  case "$arg" in
    --check) MODE="check" ;;
    --iide-only) MODE="iide" ;;
    *) echo "unknown option: $arg" >&2; exit 2 ;;
  esac
done

GHC=0
command -v ghc >/dev/null 2>&1 && GHC=1
CC=""
if command -v cc >/dev/null 2>&1; then
  CC=cc
elif command -v clang >/dev/null 2>&1; then
  CC=clang
fi

echo "raskell setup"
if [ "$GHC" = 1 ]; then
  echo "  ghc found: $(command -v ghc)"
else
  echo "  ghc NOT found - VM engine and iIde will be skipped"
fi
if [ -n "$CC" ]; then
  echo "  C compiler found: $CC ($(command -v $CC))"
else
  echo "  neither cc nor clang found - native engine will be skipped"
fi

if [ "$MODE" = "check" ]; then
  echo "check mode: nothing built"
  exit 0
fi

if [ "$MODE" = "iide" ] && [ "$GHC" != 1 ]; then
  echo "iIde requires ghc" >&2
  exit 1
fi

if [ "$MODE" != "iide" ] && [ "$GHC" = 1 ]; then
  echo "building rawhaskell-bin (VM engine)..."
  if ghc -O2 -isrc -o rawhaskell-bin src/Main/Main.hs -lssl -lcrypto -lsqlite3; then
    ./rawhaskell-bin --version
  else
    echo "VM engine build FAILED" >&2
  fi
fi

if [ "$MODE" != "iide" ] && [ -n "$CC" ]; then
  if [ -e native/runtime.c ] && [ native/runtime.c -nt native/runtime_embed.h ]; then
    echo "warning: native/runtime.c is newer than native/runtime_embed.h - regenerate the embed before trusting raskellcc" >&2
  fi
  if [ -e native/native_prelude.rhs ] && [ native/native_prelude.rhs -nt native/prelude_embed.h ]; then
    echo "warning: native/native_prelude.rhs is newer than native/prelude_embed.h - regenerate the embed before trusting raskellcc" >&2
  fi
  echo "building raskellcc (native engine) with $CC..."
  if (cd native && "$CC" -O2 -std=c99 -o raskellcc lexer.c parser.c codegen.c main.c -lm); then
    native/raskellcc --version
  else
    echo "native engine build FAILED" >&2
  fi
fi

if [ "$GHC" = 1 ]; then
  echo "building iide (terminal IDE)..."
  if ghc -O1 -isrc -iapp -o iide app/IIDE/Main.hs -lssl -lcrypto -lsqlite3; then
    ./iide --version
  else
    echo "iIde build FAILED" >&2
  fi
fi

SMOKE_FAIL=0
if [ "$MODE" != "iide" ] && [ "$GHC" = 1 ] && [ -x rawhaskell-bin ]; then
  echo "smoke: rawhaskell-bin examples/fib.rhs"
  OUT=$(./rawhaskell-bin examples/fib.rhs 2>&1) || SMOKE_FAIL=1
  if [ "$OUT" = "55" ]; then
    echo "  ok (55)"
  else
    echo "  UNEXPECTED output: $OUT" >&2
    SMOKE_FAIL=1
  fi
fi

if [ "$MODE" != "iide" ] && [ -n "$CC" ] && [ -x native/raskellcc ]; then
  echo "smoke: native/raskellcc examples/fib.rhs"
  if (cd native && ./raskellcc ../examples/fib.rhs -o ../examples/fib_smoke.out >/dev/null 2>&1) && [ -x examples/fib_smoke.out ]; then
    OUT=$(examples/fib_smoke.out 2>&1) || SMOKE_FAIL=1
    rm -f examples/fib_smoke.out
    if [ "$OUT" = "55" ]; then
      echo "  ok (55)"
    else
      echo "  UNEXPECTED output: $OUT" >&2
      SMOKE_FAIL=1
    fi
  else
    echo "  native smoke compile FAILED" >&2
    SMOKE_FAIL=1
  fi
fi

echo ""
if [ "$SMOKE_FAIL" = 0 ]; then
  echo "setup complete. run programs:"
  echo "  ./rawhaskell-bin <file.rhs>        (VM engine)"
  echo "  native/raskellcc <file.rhs>        (native engine, produces <file>.out)"
  echo "  ./iide                             (terminal IDE)"
else
  echo "setup finished with failures - see messages above" >&2
  exit 1
fi