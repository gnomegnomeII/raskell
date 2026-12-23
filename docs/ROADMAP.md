# Roadmap

What I'd do next, roughly in priority order. Each item says why it matters.

## Language

1. **Real source spans.** Thread line/column through AST and HIR so every
   error (parse, type, effect) points at the exact expression. This is the
   single biggest UX win and unlocks good LSP diagnostics, hover and rename.
2. **Higher-rank inference and generalization.** Right now the checker
   unifies eagerly and treats unknown types as `Any`. Generalizing let-bound
   definitions (HM-style) would catch real mistakes without annotations.
3. **Effect handlers.** The effect rows exist in the HIR and checker, but the
   runtime has no handler stack yet. Implementing `handle`/`perform` would
   make the effect system real instead of static-only.
4. **`break` / `next` in loops**, default arguments, and tuple patterns in
   more positions.
5. **Exhaustiveness checking** for case expressions and function clauses,
   with warnings that name the missing patterns.

## Performance

1. **Array-backed operand stack** in the VM (replaces the list stack), then
   unboxed values or tagged pointers.
2. **Extend the JIT past leaf int functions**: calls, closures, floats,
   branches on truthiness. Right now `fib` can't be JITed because of the
   self-call.
3. **Superinstruction fusion** further along the hot paths (already started:
   `load_local; load_local; cmp/add`).
4. **Memoized free-variable analysis** so deeply nested lambdas stay linear.

## Toolchain

1. **Incremental compilation** keyed by content hashes (Salsa-style queries),
   caching AST, HIR and type checking per definition.
2. **Package registry + lockfile** on top of the `.rhspkg` format.
3. **LSP**: completion and hover exist; next are go-to-definition, rename,
   formatting and code actions.
4. **Native codegen without GHC** (direct LLVM or a custom assembler path).
   The assembler and linker already exist for the VM.
5. **Cross compilation** and C ABI shared-library output.

## Tests

- Golden tests for every language feature (currently 11 cases).
- Property tests: VM vs JIT must agree on random programs; parser
  roundtrip through the formatter.
- Fuzz the parser and assembler with random input.
