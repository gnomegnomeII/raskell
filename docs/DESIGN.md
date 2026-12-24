# Design notes: why Raskell, and how it works

## Why it exists

Raskell is not trying to replace Haskell tomorrow. It is a reaction to specific
friction I ran into writing Haskell every day, and a testbed for fixes:

- **Lazy by default.** Most code is strict in practice; laziness is great when
  you want it and a space-leak factory when you don't. Raskell is strict by
  default with `lazy` / `force` as opt-in.
- **Pragma soup.** A modern Haskell file starts with a dozen `LANGUAGE`
  pragmas just to use records or strings. Raskell ships one dialect.
- **Records and strings.** Dot access, updates (`{ ..p, age: 21 }`) and one
  UTF-8 string type are core syntax, not extensions plus a lens library.
- **Tooling fragmentation.** cabal, stack, ghcup, hls and nix all want a seat.
  Raskell has one CLI: build, run, test, lint, format, LSP, web IDE.
- **Monad transformer stacks.** State and errors are local `mut` bindings and
  `try`/`catch`; effects are tracked as rows in the type checker instead.

Where Haskell is better - type classes, rich data types, decades of libraries -
Raskell simply does not compete yet. The GHC backend exists so Raskell code can
be handed to GHC's optimizer and ecosystem when that matters.

## Compilation stages

Each stage is a separate Haskell module, so it can be tested in isolation:

1. **Lexer** (`src/Lexer`): characters to tokens. Tracks line, column, whether a
   token follows a space, and whether a newline came from a real newline or a
   `;` - that last bit tells the parser where statement sequences end.
2. **Parser** (`src/Parser`): recursive descent over tokens, producing the AST
   in `src/AST`. Expression grammar is layered by precedence (assignment,
   `$`, `|>`, `||`, `&&`, comparisons, ranges, cons, concat, additive,
   multiplicative, power, application, postfix, atom). Definitions support
   patterns, guards and `where`; function bodies are indentation-scoped.
3. **Desugarer** (`src/Desugar`): AST to HIR (`src/HIR`). Records become
   structural dicts, effect annotations are collected, `mut` becomes refs,
   comprehensions become loops, and every node gets an inferred type slot.
4. **Type/effect checker** (`src/TypeCheck`): unification over HIR types with
   effect-row subsumption. Gradual: `Any` unifies with everything so scripts
   stay easy, while annotations at module boundaries are enforced. Errors carry
   the enclosing definition, call, and argument.
5. **Backends** (`src/BackendGHC`, `src/BackendLIR`): emit Haskell, LIR, C or
   assembly from the checked HIR.
6. **Compiler** (`src/Compiler`): HIR to stack bytecode - closures with
   capture analysis, pattern-match compilation, tail calls, superinstruction
   peepholes, then label resolution and register-IR lowering
   (`--regs` shows the three-address form).
7. **Optimizer** (`src/Optimize`): constant folding to a fixpoint, jump
   threading, dead-code elimination after terminators.
8. **Verifier** (`src/Verify`): abstract interpretation of stack heights over
   the control-flow graph; checks jump targets, local/capture/function indices,
   underflow and termination before anything executes.
9. **VM** (`src/VM`): executes the bytecode; the JIT may replace hot integer
   functions with native code at runtime.
10. **Linker** (`src/Linker`): `.ro` objects with sections, symbols and
    relocations are merged into a `.exe` image.

## Layout and indentation

- The conventional indentation is **two spaces**; tabs are accepted but count
  as a **single column** each, exactly like one space. Mixing tabs and spaces
  therefore changes the column arithmetic - don't mix them.
- Blocks (`class`, `def`, `if` statement form, `while`, `for`, `case`, `try`)
  end with `end`; braces (`{ ... }`) close dictionary literals, blocks passed
  to functions, and comprehension generators.
- A function body written with `=` continues on following lines while they
  are indented deeper than the definition, and a `;` always ends a statement.

## Startup and performance

- The binary starts immediately; the REPL and each run compile the ~60-function
  stdlib prelude at startup (a few milliseconds) unless `RASKELL_NO_PRELUDE`
  is set.
- The JIT pays a one-time ~0.5 s clang compile per function; after that the
  function runs natively (13x on a 2M-iteration loop). Use `--jit` or
  `RASKELL_JIT=1`.
- Native executables (`--exe`) are AOT-bundled: the program and the VM are
  compiled by GHC into one ELF binary, using a persistent object cache in
  `.raskell-cache/` for incremental rebuilds.
- The worst-case memory users can trigger is bounded by the VM's byte caps on
  network reads and the row limit on SQLite queries.

## Known limits

The type checker is gradual, not a full HM system with generalization; the
x86-64 ASM backend is a sketch while the C path (`raskellcc`) is the
supported native route; source spans exist in parser errors but not yet in
type errors; `join` on thread handles is called `await` because `join`
already means list joining.
