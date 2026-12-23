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
