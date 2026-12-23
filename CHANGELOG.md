# Changelog

All notable changes to Raskell will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/),
and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## [1.0.0] - 2024-12-23

### Added
- Initial release of Raskell (formerly RawHaskell)
- Strict-by-default evaluation with opt-in laziness
- Single standardized language specification (no pragma soup)
- Scoped dot-access records (`user.name`) with immutable updates (`{ ..u, age: 20 }`)
- One UTF-8 `String` type and one raw `Bytes` type as universal stdlib standard
- Built-in error unions (`T ! E`) with `?` operator for propagation
- Local mutability (`mut let`, `:=`) without `ST`/`StateT` boilerplate
- Explicit arenas/regions for zero-GC memory profiles
- Algebraic effects with effect row polymorphism
- Multiple backend targets:
  - GHC Haskell (instant Hackage interop)
  - LIR (low-level intermediate representation)
  - C (embedding, shared libraries, mobile)
  - ASM (bare metal, kernels)
  - Bytecode VM (scripting, REPL, fast iteration)
- Parser with Haskell-like syntax + Ruby-style `$write`/`puts`/`print`
- Lexer with string interpolation, raw blocks, and type annotations
- Desugaring pipeline: AST → HIR (records→structural, T!E→explicit, mut→ref)
- Type/Effect checker with unification, subsumption, and clear error messages
- Runtime with regions, refs, closures, and FFI escape hatches
- Single fast CLI (`raskell`) with commands for all backends
- File extension: `.rhs`

### Changed
- Renamed from RawHaskell to Raskell
- Restructured codebase into modular directories under `src/`

### Fixed
- Ambiguous type imports between AST and Lexer modules
- Integer literal parsing for hex/binary/octal
- Single-quote string escaping
- Memory management in runtime (region finalizers, dealloc)
- Pipeline operator (`|` and `|>`) parsing and compilation

## [0.1.0] - 2024-12-22 (Internal)

### Added
- Initial prototype as RawHaskell
- Basic parser, lexer, AST
- Bytecode VM with basic operations
- Simple REPL
- Fibonacci and basic arithmetic examples