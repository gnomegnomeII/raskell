# Raskell docs

Hey. This little folder is where I keep the notes on Raskell - the language
I'm building in this repo. Nothing here is marketing copy. It's just what
things do, what's half-broken, and where to look.

Start with these:

- [CHAPTERS.md](CHAPTERS.md) - a reading order for the project
- [LANGUAGE.md](LANGUAGE.md) - the language itself: syntax, types, modules,
  the assembler, and the CLI. If you read one file, read this one.
- [CONCURRENCY.md](CONCURRENCY.md) - threads (`spawn`/`await`), channels,
  the `serve` eval node, `remote_eval`, and the value codec.
- [EDITORS.md](EDITORS.md) - the Vim/Neovim/LazyVim/VSCode setups, what the
  language server supports, and the `raskell web` IDE.
- [BENCHMARKS.md](BENCHMARKS.md) - what I measured and on what hardware.
  Short version: a list loop went from ~3.4s to ~0.03s once I stopped
  indexing lists by position, and the JIT takes a 2M-iteration loop from
  3.6s to under a second.
- [DESIGN.md](DESIGN.md) - why Raskell exists, the compilation stages,
  indentation rules, startup and performance notes.
- [OBJECT_FORMAT.md](OBJECT_FORMAT.md) - the `.ro` / `.exe` file format.
  My own format; its limitations are listed in the doc.
- [MEMORY.md](MEMORY.md) - the value model, regions, mutable arrays and
  string buffers, and the allocator hook.
- [ABI.md](ABI.md) - the Raskell value representation, calling convention,
  and the FFI for calling C.
- [STDLIB.md](STDLIB.md) - every standard-library package with its API.
- [IIDE.md](IIDE.md) - iIde, the terminal IDE that links the real
  compiler and VM.

There are also per-editor notes under `editors/` (Vim, Neovim/LazyVim,
VSCode) if you want highlighting and diagnostics while you write code;
[EDITORS.md](EDITORS.md) summarizes them.

## Where things actually stand

Raskell 1.0 runs real programs: the VM, the compiler, the type checker,
the linker, the JIT, and the assembler all work, and a second compiler
written in C passes the same test suite. What is still rough is said so in
the docs - start with [ROADMAP.md](ROADMAP.md). If a doc claims something
works, I ran it at least once.

## If you're new here

Build it, then poke at it:

```bash
ghc -O2 -isrc -o rawhaskell-bin src/Main/Main.hs -lssl -lcrypto
./rawhaskell-bin examples/test2.rhs
./rawhaskell-bin --repl
```

The REPL is the fastest way to get a feel for the language. Type `puts "hi"`,
try a `class`, try a list comprehension. If something surprises you, that's
probably a bug worth reporting.
