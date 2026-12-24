#!/usr/bin/env bash
set -e
cd "$(dirname "$0")"
xxd -i runtime.c > runtime_embed.h
cc -O2 -std=c99 -Wall -o raskellcc lexer.c parser.c codegen.c main.c -lm
echo "built raskellcc"
