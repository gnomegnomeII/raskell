# Chapters

A reading order for the project, like chapters of a book.

1. [README](../README.md) - what Raskell is, how to build and run it.
2. [Language reference](LANGUAGE.md) - the surface language: syntax, types,
   modules, classes, concurrency, the assembler.
3. [Design notes](DESIGN.md) - why Raskell exists, the ten compilation
   stages, indentation rules, startup and performance.
4. [Object format](OBJECT_FORMAT.md) - the `.ro` / `.exe` binary containers.
5. [Benchmarks](BENCHMARKS.md) - measured numbers and what they mean.
6. [Concurrency and distribution](CONCURRENCY.md) - threads, channels,
   `remote_eval`, and the marshal codec.
7. [Editors](EDITORS.md) - VSCode, Neovim, Vim, Helix setup.
8. [Roadmap](ROADMAP.md) - what is next, roughly in priority order.

## Source map

The implementation reads roughly in pipeline order:

| Chapter | Module |
|---|---|
| Tokens | `src/Lexer/Lexer.hs` |
| Syntax tree | `src/AST/AST.hs` |
| Parsing | `src/Parser/Parser.hs` |
| Intermediate representation | `src/HIR/HIR.hs` |
| Lowering | `src/Desugar/Desugar.hs` |
| Types and effects | `src/TypeCheck/TypeCheck.hs` |
| Bytecode compilation | `src/Compiler/Compiler.hs` |
| Register lowering | `src/Compiler/RegLower.hs` |
| Optimization | `src/Optimize/Optimize.hs` |
| Verification | `src/Verify/Verify.hs` |
| Virtual machine | `src/VM/VM.hs` |
| JIT | `src/JIT/JIT.hs` |
| Assembler | `src/Assembler/Assembler.hs` |
| Object and linking | `src/Linker/Linker.hs` |
| CLI | `src/Main/Main.hs` |
