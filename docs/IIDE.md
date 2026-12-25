# iIde - the Raskell IDE

iIde is a terminal IDE for Raskell. It is not a web app: it is a single
native binary that links the real Raskell compiler and the real VM, so
what you edit, build and debug in iIde is exactly what `raskellcc` and
`rawhaskell-bin` do on the command line.

```bash
# build it (links the compiler + VM from src/)
bash scripts/build_iide.sh
# or manually:
ghc -O1 -isrc -iapp -o iide app/IIDE/Main.hs -lssl -lcrypto -lsqlite3

# open the editor
./iide examples/fib.rhs

# headless modes
./iide --check examples/fib.rhs        # parse + lint + compile
./iide --run examples/fib.rhs          # run through the real VM
./iide --debug app.rhs --break=fib --trace
```

## The editor

Full-screen terminal UI:

- **File list** on the left: every `.rhs`/`.rk` file in the working
  directory; the active file is highlighted.
- **Editor pane** with syntax highlighting from the real lexer: keywords
  magenta, strings green, numbers cyan, symbols yellow, globals red,
  types yellow, operators gray, comments gray.
- **Diagnostics panel** below: parse errors (with the compiler's own
  `line N:` messages), lint warnings, and build status.
- **Status and hint lines** at the bottom.

### Keys

| key | action |
|---|---|
| typing / Enter / Backspace / arrows | edit |
| `Tab` | insert two spaces |
| `Ctrl-S` | save + check |
| `Ctrl-B` | build (parse, type-check, compile, verify) |
| `Ctrl-R` | run (real VM, in-process) |
| `Ctrl-D` | debug run (trace + breakpoints) |
| `Ctrl-N` | toggle breakpoint on the word under the cursor |
| `Ctrl-L` | lint |
| `Ctrl-Q` | quit |

## The debugger

`Ctrl-D` (or `iide --debug file.rhs --break=fn --trace`) runs the program
through the real VM with a debug hook installed at every function entry.

- `--trace` prints every call with its evaluated arguments, numbered.
- `--break=fn` pauses at the entry of function `fn`. Multiple `--break`
  flags stack.
- At a break: `Enter` continues, `q` aborts (exit 130), `b` turns all
  remaining breakpoints off for this run.

The same hook powers `rawhaskell-bin --debug`, so scripts can debug
without the IDE.

## Work tools

- `--check` runs the full pipeline the language ships with: lexer,
  parser, desugarer, type/effect checker, bytecode compiler, verifier,
  and the lint pass. Exit status is nonzero on any error.
- `--run` executes through `Session.runProgramWithArgs`, the same entry
  point as `rawhaskell-bin`, including `$args` and `$ENV` globals.
- The editor's build button uses the same `compileSource` the CLI uses,
  so IDE diagnostics and CLI diagnostics are the same diagnostics.

## Building from source

`scripts/build_iide.sh` builds `iide` against the sources in `src/`:

```bash
bash scripts/build_iide.sh        # produces ./iide
```

Requirements: GHC with the `unix` package (terminal raw mode goes through
libc `cfmakeraw`/`tcgetattr`/`tcsetattr` directly), plus the same link
libraries as the main binary (`ssl`, `crypto`, `sqlite3`).
