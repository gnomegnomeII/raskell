# Benchmarks

All numbers on a Termux/aarch64 Android device, `ghc -O2`, single run (`time`).
Programs live in `bench/`.

| Program | What it does | Time |
|---|---|---|
| `fib.rhs` | naive `fib 25` recursion | ~0.10 s |
| `list.rhs` | 20k-element list: comprehension, map, reduce | ~0.03 s |
| `oop.rhs` | 20k method calls on a mutable object | ~0.03 s |
| `loop.rhs` (interpreter) | 2M-iteration `while` loop | ~3.6 s |
| `loop.rhs` (`--jit`) | same, compiled to native C at runtime | ~0.77 s |

The JIT run includes ~0.5 s of clang compilation on first call; the loop
itself runs ~13x faster (0.27 s vs 3.5 s of user time).

Runtime primitives (10M stack ops / 1M allocations):

```
SlimStack (list) push/pop       13.59 M ops/s
VM.Stack (array) push/pop       14.42 M ops/s
IORef counter (reference)      19.05 M ops/s
Slim arena alloc               34.26 M ops/s
Region alloc (old)              6.39 M ops/s   (5.2x slower)
```

Superinstruction fusion (`load_local; load_local; add|le|lt` and
`load_local; push_int; add|sub|mul`) cut the interpreter loop from 3.6 s to
3.1 s (~14%) on top of everything else.

Before the head/tail loop rewrite, `list.rhs` and `oop.rhs` took ~3.4 s and
~3.2 s: index-based iteration over lists was quadratic. Walking the list with
head/tail made them ~100x faster.

## Reproducing

```bash
ghc -O2 -isrc -o rawhaskell-bin src/Main/Main.hs
time ./rawhaskell-bin bench/fib.rhs
time ./rawhaskell-bin bench/list.rhs
time ./rawhaskell-bin bench/oop.rhs
```
