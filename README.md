# Raskell

<img src="site/logo.jpg" alt="Raskell logo" width="96">

Raskell is a strict, functional language I'm building in Haskell. It takes
Haskell's expression syntax (function application, pattern matching, guards,
comprehensions) and borrows a bit of Ruby's ergonomics (`puts`, blocks like
`{ |x| x * 2 }`, classes with `end`). It used to be called RawHaskell; I
shortened the name to Raskell.

Everything here is written in Haskell: the parser, the compiler, the VM, the
type checker, the linker, the JIT, and the assembler. No shortcuts through
other languages' runtimes, except GHC itself when you ask for a native
executable.

## Try it

```bash
ghc -O2 -isrc -o rawhaskell-bin src/Main/Main.hs -lssl -lcrypto
./rawhaskell-bin examples/test2.rhs
./rawhaskell-bin --repl
```

A taste:

```haskell
fib n = if n < 2 then n else fib (n-1) + fib (n-2)
puts (fib 25)

evens = [x | x <- 1..100, x % 2 == 0]
```

```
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
  inheritance, blocks, comprehensions, pipelines, ranges, dicts, string
  interpolation, try/catch/throw, mutable locals, refs, lazy/force, and a
  module system with `import`.
- A bytecode compiler, an optimizing pass, a verifier, and a stack VM.
- A JIT that turns hot functions into native code through clang and dlopen.
- An assembler for the VM's own instruction set, with binary
  encoding/decoding.
- A type/effect checker with did-you-mean errors.
- Backends that emit GHC Haskell, LIR, C, and x86-64 assembly.
- My own `.ro` object format and a linker that produces `.exe` images, plus
  native executables via `--exe`.
- Sockets and TLS over OpenSSL (no curl), SHA-256, random bytes, Base64.
- A package format (`.rhspkg`), an LSP server, editor configs for Vim,
  Neovim/LazyVim, and VSCode.

File extensions: `.rhs` and `.rk` are sources, `.ro` objects, `.exe` linked
images.

## Honest status

This is an early, working project - not a finished language. Some things are
solid (the VM, the compiler, the linker pipeline), some are rough (the type
checker is gradual and forgiving, the C/ASM backends are sketches, and the
`.exe` image currently runs through the VM). The docs say which is which.

## Docs

See [docs/](docs/README.md) - start with [LANGUAGE.md](docs/LANGUAGE.md).

## Name

RawHaskell -> Raskell. Same idea, shorter to type.

## License

MIT
