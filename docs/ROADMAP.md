# Roadmap

Where the language stands and what I'd do next.

## Done

- The full surface language: functions, pattern matching, guards, `where`,
  classes with inheritance, `super`, `attr`, defined setters, blocks,
  list/dict comprehensions, pipelines, ranges, string interpolation
  (nested), try/catch, `mut`/`:=`, refs, `lazy`/`force`, `break`/`next`,
  postfix modifiers, backtick operators.
- Bytecode compiler, ten-pass optimizer suite (fold/algebraic/strength/
  peephole/copyprop/CSE/deadloads/lambda/jumpthreads/deadcode) with LICM,
  lambda inlining and a three-level verified fallback; verifier; stack VM;
  JIT for hot integer functions; register lowering with live-interval
  allocation.
- Assembler and linker for the VM's own `.ro`/`.exe` formats; `.exe`
  linking is now encrypted (ChaCha20 + SHA-256, tamper-evident, optional
  user keys) with legacy plaintext compatibility.
- Backend emitters: self-contained compilable C99 (`--c`), x64/aarch64/
  arm32 assembly (`--asm`), LLVM IR (`--llvm`); bytecode disassembler
  (`--disasm`), call graphs (`--callgraph`), LIR verification
  (`--verify-ir`), VM call-history tracing (`RASK_TRACES`).
- Standard prelude (~105 functions incl. composition helpers and the
  dynamic-object toolkit) and stdlib packages: json, strutil,
  list, math, matrix, matrix2, stats, stats2, ai, dyn, quantum, and more
  (37 total).
- Concurrency (`spawn`/`await`), channels, marshalling, distributed eval
  node, SQLite, HTTP/HTTPS over OpenSSL, SHA-256/Base64.
- LSP with diagnostics, hover, completion, go-to-definition, rename,
  formatting; editor configs for Vim, Neovim/LazyVim, Helix, VSCode.
- A native compiler in C (`native/`) that emits C with an embedded runtime
  and cross-targets Linux/macOS/Windows; generated C carries `#line`
  directives mapping warnings and traces back to original source lines;
  270+ builtins with caret diagnostics. Both implementations pass the same
  golden suite (55 cases) with identical output.
- Lint warnings for non-exhaustive matches, shadowing, unused parameters.

## Next

1. **Source spans.** Native side is mapped (`#line` directives; runtime
   errors could grow source lines), and VM errors carry `<fn>@pc` with
   call history. Still missing: line/column threaded through AST and HIR so
   type errors point at the exact expression. Biggest remaining UX win.
2. **Real HM inference.** The checker is gradual; generalizing let-bound
   definitions would catch more mistakes without annotations.
3. **Effect handlers.** Effect rows exist in HIR and the checker, but there
   is no runtime handler stack. `handle`/`perform` would make the effect
   system real instead of static-only.
4. **Windows/macOS validation on real hardware.** The C compiler's
   cross-output links through MinGW/Xcode toolchains; end-to-end runs on
   those platforms are still unverified.
5. **JIT beyond leaf functions.** Calls, closures, floats and branches in
   JITed code; today only self-recursive integer functions qualify.
6. **Array-backed VM operand stack.** Benchmarked ~6% faster in isolation;
   worth doing alongside unboxed values rather than alone.
7. **Package registry + lockfile** on top of the `.rhspkg` format.
8. **Property tests:** VM vs JIT agreement on random programs, parser
   round-trip through the formatter, fuzzing for the parser and assembler.

## Known quirks

- At the top level, a `mut`/`var` declaration isn't visible to later
  top-level statements until it is assigned again; inside functions it
  behaves as expected.
- `remote_eval` has an intermittent hang/overread in the distributed path.
- `io_uring` support is detected but disabled on platforms that block it.
