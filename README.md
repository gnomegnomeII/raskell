# Raskell

<img src="site/logo.jpg" alt="Raskell logo" width="96">

Raskell is a strict, functional language I'm building. It takes Haskell's
expression syntax (function application, pattern matching, guards,
comprehensions) and borrows a bit of Ruby's ergonomics (`puts`, blocks like
`{ |x| x * 2 }`, classes with `end`). It used to be called RawHaskell; I
shortened the name to Raskell.

There are two implementations:

- A Haskell one: parser, bytecode compiler, optimizer, verifier, stack VM,
  JIT, assembler, linker, LSP, package manager, web IDE. Built with GHC.
- A C one (`native/`): a self-hosting-style compiler with no dependency on
  GHC at runtime. It compiles `.rhs` programs to C with an embedded runtime
  and invokes a platform C compiler, producing executables for Linux, macOS
  and Windows.

## Try it

```bash
# Haskell implementation
ghc -O2 -isrc -o rawhaskell-bin src/Main/Main.hs -lssl -lcrypto -lsqlite3
./rawhaskell-bin examples/test2.rhs
./rawhaskell-bin --repl

# C implementation
cc -std=c99 -O2 -o raskellcc native/lexer.c native/parser.c native/codegen.c native/main.c -lm
./raskellcc examples/fib.rhs          # produces fib.out (fib.exe on Windows)
./fib.out
```

A taste:

```haskell
fib n = if n < 2 then n else fib (n-1) + fib (n-2)
puts (fib 25)

evens = [x | x <- 1..100, x % 2 == 0]
```

```haskell
class Point
  def init(x, y)
    @x = x
    @y = y
  end
  def move(dx, dy)
    @x = @x + dx
    @y = @y + dy
    self
  end
end
```

## What works today

- The language: functions, pattern matching, guards, classes with
  inheritance and `super`, `attr` accessors, blocks, comprehensions (list
  and dict), pipelines, ranges, dicts, string interpolation, slices,
  destructuring assignment, `in`/`not in` membership, bitwise operators,
  `sprintf` formatting, universal iteration (`for ch in "str"`,
  `for [k, v] in dict`), try/catch, mutable locals, refs, `lazy`/`force`,
  `break`/`next`, and a module system with `import`.
- A bytecode compiler with a ten-pass optimizer suite (constant folding,
  algebraic simplification, strength reduction, peepholes, copy propagation,
  CSE, dead-load elimination, lambda inlining, jump threading, dead-code
  elimination), loop-invariant code motion, a three-level verified fallback,
  and a stack VM. Debug and tuning knobs: `RASK_OPT`, `RASK_LICM`,
  `RASK_TRACES`, `RASK_TRACE`.
- Backends: `--c` emits self-contained compilable C99, `--asm` emits x64 /
  aarch64 / arm32 assembly, `--llvm` emits LLVM IR, `--bc`/`--disasm`
  dump annotated bytecode with stack effects and resolved jumps,
  `--callgraph` prints the call graph, `--verify-ir` checks the LIR layer.
- A JIT that turns hot functions into native code through clang and dlopen,
  with dump/debug tooling (`RASK_JIT_DUMP`, `RASKELL_JIT_DEBUG`).
- An assembler for the VM's own instruction set, with binary
  encoding/decoding.
- A type/effect checker with did-you-mean errors, and a lint pass that
  warns about non-exhaustive matches.
- A standard prelude of ~105 functions (composition helpers, dynamic
  ergonomics), plus 37 stdlib packages: `ai`, `dyn`,
  `binary`, `json`, `list`, `math`, `matrix`, `matrix2`, `quantum`,
  `random`, `stats`, `stats2`, `strutil`, `term`, `struct`, `sortlib`,
  `ml`, `graph`, `text`, `encoding`, `jsonpath`, `csv`, `ini`, `templ`,
  `diff`, `datetime`, `geometry`, `units`, `ledger`, `compress`,
  `bigint`, `rational`, `complex2`, `calculus`, `path`, `validate`,
  `maybe` - all documented in [docs/STDLIB.md](docs/STDLIB.md).
- iIde, a terminal IDE linking the real compiler and VM: editing with
  syntax highlighting, diagnostics, build/run, and a function-level
  debugger ([docs/IIDE.md](docs/IIDE.md)).
- Sockets and TLS over OpenSSL, SHA-256, random bytes, Base64, SQLite.
- Encrypted `.exe` linking: `.ro` objects link into ChaCha20+SHA-256
  encrypted containers (tamper-evident, `--key` for real secrecy, legacy
  plaintext still loads). The C compiler embeds 270+ builtins with caret
  diagnostics and `#line`-mapped generated C.
- Threads (`spawn`/`await`), channels, value marshalling, and a distributed
  eval node (`raskell serve` / `remote_eval`).
- Systems layer: regions, mutable arrays and string buffers, stream I/O,
  a documented ABI with C FFI (`ffi_lib`/`ffi_sym`/`ffi_call`), and an
  allocator hook.
- A package format (`.rhspkg`), an LSP server, editor configs for Vim,
  Neovim/LazyVim, Helix, and VSCode.
- The C compiler cross-targets Linux, macOS and Windows and passes the same
  golden test suite as the VM, with byte-identical output.

File extensions: `.rhs` and `.rk` are sources, `.ro` objects, `.exe`
encrypted linked images, `.rasm` VM assembly, `.rhspkg` packages.

## Status

Raskell is at 1.3. Both implementations pass the same 55-case golden suite
with identical output. Runtime errors carry function name and pc
(`RASK_TRACES=1` adds call history), and native generated C maps back to
source lines via `#line` directives. The remaining limitations are
deliberate, documented ones: the type checker is gradual rather than a full
Hindley-Milner engine, VM-side error messages don't carry source spans
yet, and the C compiler's Windows/macOS paths are exercised through
cross-toolchains rather than on the machines themselves. See
[docs/ROADMAP.md](docs/ROADMAP.md).

## Docs

See [docs/](docs/README.md) - start with [LANGUAGE.md](docs/LANGUAGE.md).

## Name

RawHaskell -> Raskell. Same idea, shorter to type.

## License

MIT
