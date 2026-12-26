#!/usr/bin/env bash
set -e
cd "$(dirname "$0")"
cc -fsyntax-only -std=c99 runtime.c
xxd -i -n native_runtime_c runtime.c > runtime_embed.h
cc -O2 -std=c99 -Wall -o raskellcc lexer.c parser.c codegen.c main.c -lm
echo "built raskellcc"