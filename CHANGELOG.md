# Changelog

All notable changes to Raskell will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/),
and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## [1.2.0] - 2026-12-25

The "huge" release: the standard library grew from 11 packages to 36, the
codebase passed 50k lines, and two real compiler bugs got fixed along the
way (closure capture over later parameters, and trailing blocks being
stolen by call arguments).

### Added
- 25 new stdlib packages, all pure Raskell, all covered by dual-engine
  goldens: `struct` (heaps, LRU, union-find, trie, BST, bitset, deque),
  `sortlib` (7 sorts + binary/lower/upper-bound + Kadane + two-sum +
  exponential/jump search), `search` folded into sortlib, `bigint`
  (unbounded integers, Karatsuba, modular inverse, primality, base
  conversion), `rational` (exact fractions, continued fractions),
  `complex2` (complex exp/log/trig/DFT with hand-rolled series),
  `calculus` (Simpson/Romberg, Newton/bisection/secant, RK4/Euler,
  Lagrange), `matrix2` (LU, Cholesky, Gauss-Jordan inverse, eigen via
  power iteration, RREF, Gram-Schmidt, Kronecker), `ml` (k-means, k-NN,
  ID3 decision trees, naive Bayes, gradient-descent linear + logistic
  regression, confusion matrices), `stats2` (distributions, Welch t,
  chi-square, EMA, bootstrap), `graph` (BFS/DFS, Dijkstra, Kahn topo,
  Kruskal/Prim MST, bipartite, clustering), `text` (Levenshtein,
  Soundex, n-grams, casing, wrapping), `encoding` (URL/HTML/base32/
  morse/RLE/xor), `jsonpath`, `csv`, `ini`, `templ` ({{var}}, loops,
  ifs), `diff` (LCS), `datetime` (JDN, Easter, month clamping),
  `geometry` (convex hull, point-in-polygon, segment intersection,
  Bresenham), `units` (six categories + temperature), `ledger` (cent
  arithmetic, amortization, NPV/IRR), `compress` (RLE, Huffman, CRC-16),
  `path`, `validate`, `maybe` (Option + Result)
- `docs/STDLIB.md` documenting all 36 packages; `docs/IIDE.md`
- iIde, the terminal IDE (app/IIDE): real editor with lexer-driven
  syntax highlighting, file list, diagnostics panel, build/run/debug via
  the in-process compiler and VM; `--check`/`--run`/`--debug` headless
  modes; function-level debugger with `--break=fn` and `--trace`
- `rawhaskell-bin --debug file.rhs --break=fn --trace` standalone
  debugger (VM debug hook at function entry)
- Prelude: 31 new functions (trimStart/trimEnd, groupConsecutive,
  uniqueBy, intersect, difference, isSubset, allDifferent, safeDiv,
  safeMod, roundTo-adjacent helpers, padding, casing, degrees/radians)
- Systems-layer goldens: `stdlib_base` (term/random/binary),
  `stats2_test`, `path_validate_test`, `maybe_test`, plus goldens for
  the json/list/strutil/matrix/ai demos (53 cases total)
- `examples/algorithms.rhs`, `examples/maybe_demo.rhs`,
  `examples/showcase.rhs`, `examples/donut.rhs` (ASCII 3D renderer)
- tests/run_native.sh: native-suite runner with build timeouts sized for
  slow hosts

### Fixed
- Trailing blocks after a call are now arguments of that call instead of
  being stolen by the last argument: `f "x" { |y| y }` previously parsed
  as `f("x"{|y|y})` ("not callable") in both engines
- Closures now capture the parameter they reference instead of binding
  positionally to the first parameter (both engines)
- C engine: top-level function definitions in user code now shadow
  same-named prelude/module definitions (unit-tagged grouping; previously
  the prelude won), matching the Haskell engine
- `{}` evaluates to the empty dict (was: a function value)
- `not e` works as a word-level negation operator (both engines)
- `sprintf "%.Nf"`: identical rounding in both engines (scale-and-round
  with half-to-even), negative zero preserved, huge values fall back to
  the platform formatter
- `flatten` is deep in the C runtime too (was shallow; VM was deep)
- `to_i "3.5"` parses the integer prefix in the VM (was 35; native gave 3)
- `stdlib/binary.rhs` hexDump ASCII column (asciiOf returned a list)

### Changed
- Version 1.2.0 across cabal, both binaries, and iIde

## [1.1.0] - 2026-12-25

### Added
- Membership operators `in` / `not in` for lists (elements), strings
  (substrings) and dicts (keys); expression-level, both implementations
- Slices with inclusive, clamping, open-ended bounds: `xs[1..2]`, `xs[2..]`,
  `xs[..1]`, `xs[..]` over lists and strings
- Destructuring assignment: `[a, b, c] = expr` (right side evaluated once,
  swap idiom works), nested statements and top level
- `sprintf fmt args...` printf-style formatting: `%d %i %u %s %f %e %g %x
  %X %o %c %%` with `-`/`0` flags, width and precision
- Bitwise operators on integers: `&`, `^`, `>>`, unary `~`
- Universal iteration: `for` loops and comprehension generators accept
  strings (as characters), dicts (as `[key, value]` pairs), ranges and
  single values, via the `items` builtin
- Base conversion: `int_of_base str base` and `to_s_base n base` (2..36)
- Prelude: `roundTo`, `minOf`, `maxOf`, `sortDesc`, `padLeft`, `padRight`,
  `spaces`
- Golden case `features` covering all of the above; 34 cases now pass with
  identical output on both implementations

### Changed
- `in` inside a `let` binding's value still terminates the binding
  (`let x = 1 in x` parses as before); everywhere else it is the membership
  operator

## [1.0.1] - 2026-12-25

### Added
- Systems layer, identical in both implementations:
  - Memory & lifetime management: regions (`region_new`/`region_alloc`/
    `region_free`/`region_bytes`) as explicit arenas over raw bytes
  - Mutable collections: growable arrays (`arr_new`, `arr_push`, `arr_get`,
    `arr_set`, `arr_len`, `arr_pop`, `arr_to_list`, `arr_from_list`) and
    string buffers (`strbuf_new`, `strbuf_push`, `strbuf_str`, `strbuf_len`)
  - Stream I/O: `io_open`, `io_read`, `io_write`, `io_seek`, `io_eof`,
    `io_flush`, `io_close` over FILE handles
  - Allocator hook: `set_alloc_hook` observes region/array/strbuf
    allocation events; `mem_stats()` reports process totals and live
    handle counts
  - Own ABI with FFI: value representation and calling convention
    documented in docs/ABI.md; `ffi_lib`/`ffi_sym`/`ffi_call`/`ffi_close`
    call C through signature-driven trampolines (31 argument patterns,
    GP/FP register routing, up to 4 arguments, string copies both ways);
    demo in examples/ffi_demo.rhs with examples/ffi/mylib.c
- docs/MEMORY.md and docs/ABI.md; docs/README.md and docs/LANGUAGE.md link
  them
- tests/run_native.sh: golden suite through raskellcc with build timeouts
  sized for slower hosts (donut compiles in ~10 s here, 180 s budget)
- examples/donut.rhs: rotating shaded ASCII donut, pure Raskell (series
  trigonometry, perspective projection, per-row z-buffer, luminance ramp);
  32nd golden case, byte-identical output in VM and native

### Fixed
- Native suite timeouts no longer fail slow compiles (donut case)
- io_test.tmp test artifact is gitignored

## [1.0.0] - 2026-12-25

Raskell 1.0: the language, its two implementations, and the toolchain are
stable and covered by a 31-case golden suite that both implementations pass
with identical output. This entry replaces an earlier 1.0.0 draft that
listed features (arena runtime, runtime effect handlers, error unions)
that never shipped as described; everything below is in the tree and
tested.

### Added
- The language: functions, pattern matching, guards, `where`, classes with
  inheritance, `super`, `attr` accessors, defined setters, blocks, list and
  dict comprehensions, pipelines, ranges, dicts, nested string
  interpolation, try/catch/throw, `mut`/`:=`, refs, `lazy`/`force`,
  `break`/`next`, postfix modifiers, backtick operators, `?:`
- Standard prelude (~55 functions) and stdlib packages: `json`, `strutil`,
  `list`, `math`, `matrix`, `stats`, `ai`, `quantum` (qubit states, gates,
  Bell pairs, Grover, QFT, seeded measurement)
- Haskell implementation: lexer, parser, bytecode compiler, optimizer,
  verifier, stack VM, JIT for hot integer functions, register lowering
  with live-interval allocation, assembler and linker for `.ro`/`.exe`,
  LSP (diagnostics, hover, completion, go-to-definition, rename,
  formatting), package manager, web IDE
- Native compiler in C99 (`native/raskellcc`): same front end, emits C with
  an embedded runtime, cross-targets Linux/macOS/Windows, `--emit-c`,
  `--cc`, `--keep-c`; output naming `<stem>.out` (POSIX) / `<stem>.exe`
  (Windows)
- Runtime facilities: sockets and TLS over OpenSSL, SHA-256, Base64,
  random bytes, SQLite bindings, threads (`spawn`/`await`), channels,
  value marshalling, distributed eval node (`raskell serve` /
  `remote_eval`)
- Editor support for Vim, Neovim/LazyVim, Helix, VSCode
- Golden test suite (31 cases) run by both implementations; a lint pass
  warning on non-exhaustive matches, shadowing, and unused parameters

### Fixed
- Method-call argument parsing no longer swallows tight indexing
  (`parsed.choices[0].message.content` parses as chained index/method
  access)
- Assignments inside functions shadow prelude functions and builtins
  instead of writing their global slots (`pairs = ...` inside a function
  no longer corrupts the `pairs` prelude function)
- Tail calls on partial applications and class constructors
  (`max_by f xs` in tail position)
- Property assignment calls a defined setter before writing the field;
  `attr` getters return `nil` for unset fields instead of recursing
- `super` resolves from the defining class, so override chains work
- Integer division floors toward negative infinity (Haskell semantics)
- Float display matches Haskell's shortest round-trip with scientific
  notation outside [0.1, 1e7); `round` is half-to-even
- Marshal round-trips functions with captures; unmarshal accepts dict
  receivers
- Lexer: interpolation segments no longer duplicate; nested string
  interpolation lexes correctly
- Windows runtime uses `ReleaseSRWLockExclusive`; HTTP requests send a
  conventional `Accept` header

## [0.1.0] - 2024-12-22 (Internal)

### Added
- Initial prototype as RawHaskell
- Basic parser, lexer, AST
- Bytecode VM with basic operations
- Simple REPL
- Fibonacci and basic arithmetic examples
