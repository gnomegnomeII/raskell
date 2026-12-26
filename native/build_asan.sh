#!/usr/bin/env bash
# Sanitizer build for the native toolchain.
#
# raskellcc_asan: the compiler (lexer/parser/codegen/main) plus runtime.c built
# directly with ASan+UBSan. runtime.c has no main() and its value-runtime code
# is only referenced by generated programs, so the linker keeps it as dead code
# inside the compiler; it is harmless there. The runtime is exercised under
# sanitizers through the generated-program mode below.
#
# Generated-program mode: ./build_asan.sh prog.rhs [more.rhs ...]
#   1. runs raskellcc_asan --emit-c (sanitized compiler parses/codegens the input)
#   2. compiles the generated C (which embeds the full runtime source) with ASan+UBSan
#   3. runs the result; every ASan/UBSan finding prints to stderr
#
# NOTE: LeakSanitizer is broken on this Android/Termux device (fatal error at
# exit under ptrace restrictions), so detect_leaks=0 is forced here. Runtime
# leak reporting is covered by RASK_LEAK_CHECK=1 instead.
#
# KNOWN BLOCKER: main.c strip_directive_lines() has a 1-byte heap-buffer-
# overflow (cap = strlen(source)+1, but a source without a trailing newline
# gets '\n' + '\0' appended at index strlen(source)+1). The embedded prelude
# is passed without its trailing newline, so EVERY --emit-c run trips ASan
# before producing output. Until that is fixed, generated-program mode needs
# a main.c variant with cap = strlen(source)+2 (diagnostic workaround).
set -e
cd "$(dirname "$0")"
export ASAN_OPTIONS=detect_leaks=0
export UBSAN_OPTIONS=print_stacktrace=1
cc -std=c99 -g -O1 -fsanitize=address,undefined -o raskellcc_asan lexer.c parser.c codegen.c main.c runtime.c -lm
echo "built raskellcc_asan"
if [ $# -ge 1 ]; then
  for src in "$@"; do
    stem="$(basename "$src" .rhs)"
    ./raskellcc_asan --emit-c "$src" -o "$stem.asan.c" >/dev/null
    cc -std=c99 -g -O1 -fsanitize=address,undefined -o "$stem.asan" "$stem.asan.c" -lm -pthread
    echo "--- running $stem.asan ---"
    "./$stem.asan"
    echo "--- $stem.asan exit=$? ---"
  done
fi