# The Raskell ABI

Raskell defines its own application binary interface between programs, the
runtime, and foreign code. It is implemented by `native/runtime.c` (source of
truth) and mirrored by the VM in `src/VM/VM.hs`.

## Values

Every value crossing a call boundary is a tagged struct:

```c
typedef enum {
  RS_NIL, RS_INT, RS_FLOAT, RS_BOOL, RS_STR, RS_SYM,
  RS_LIST, RS_DICT, RS_FUNC, RS_CELL, RS_OBJECT
} RsTag;

struct RsValue {
  RsTag tag;
  int64_t i;        /* RS_INT, addresses, handles */
  double f;         /* RS_FLOAT */
  int b;            /* RS_BOOL */
  char *s;          /* RS_STR / RS_SYM bytes (not NUL-terminated) */
  size_t slen;
  RsList *list;     /* RS_LIST: {items, len, cap} */
  RsDict *dict;     /* RS_DICT: open-addressed {key, val} pairs */
  RsClosure *fn;    /* RS_FUNC: code id or builtin id, captures, bound args */
  RsCell *cell;     /* RS_CELL: one mutable slot (refs) */
  RsObject *obj;    /* RS_OBJECT: field dict + class */
};
```

Strings carry a length and are not NUL-terminated; FFI boundaries copy to
NUL-terminated C strings and back. Dicts preserve insertion order.

## Calling convention

Raskell-to-Raskell calls use a stack convention, identical in both
implementations:

- The caller pushes the callee, then the arguments, left to right, then
  executes `call n` (or `tail_call n`).
- The callee receives `(nargs, RsValue *args, closure)`; arity mismatches
  throw `wrong number of arguments` for functions, and build partial
  applications for builtins marked higher-order.
- Return values pass back on the value stack.
- Closures carry captures (boxed cells when captured locals mutate) and
  pre-bound arguments; partial application allocates a new closure with the
  bound prefix.

Integer division floors toward negative infinity; `round` is half-to-even;
floats print with shortest round-trip digits, scientific outside
[0.1, 1e7).

## The FFI: calling C

The systems layer opens shared libraries, resolves symbols, and calls them
through signature-driven trampolines:

```haskell
lib = ffi_lib "./libmylib.so"        -- dlopen / LoadLibrary
add2 = ffi_sym lib "rs_add2"         -- dlsym / GetProcAddress
puts (ffi_call add2 "ii)i" [20, 22]) -- 42
```

### Signature strings

`ffi_call sym "ARG...)RET" [args]`:

| char | argument meaning | register class |
|---|---|---|
| `i` | Int64, passed by value | GP |
| `p` | pointer, passed as Int64 address | GP |
| `s` | Raskell string, copied to NUL-terminated `char *` | GP |
| `d` | Float64 | FP |

Return kinds: `i`/`p` (Int64), `d` (Float64), `s` (copies the returned
`char *`), `v` (nil). Up to 4 arguments. On arm64 and x86-64 the trampolines
place GP arguments in the platform's integer registers and `d` arguments in
the platform's FP registers, in argument order, so any C prototype made of
those types is callable - including mixed ones like `"idi)i"`.

Rules and limits:

- String arguments are copied; the copy is freed after the call. Callees
  must not retain pointers to them.
- String returns are copied into Raskell strings; the original pointer is
  the callee's business (free it through a second FFI call if it was
  malloc'ed).
- Pointer arguments and returns are plain integers: pass the address
  `region_alloc` gave you, store results back through `arr_set` or by
  writing your own accessor.
- The Haskell VM implements the GP subset (`i`/`p`/`s` args, all return
  kinds); `d` arguments report an error asking for the native runtime.

### Native trampolines

`runtime.c` generates one trampoline per (argument pattern, return class)
- 31 patterns x 2 - through a macro taking a typedef'd function pointer, so
calls never go through libffi and never re-interpret memory unsafely beyond
the declared signature.

## Library lifecycle

`ffi_lib` returns a handle; `ffi_close lib` releases it (`dlclose`). Symbols
stay valid for the lifetime of their library. Both implementations keep
tables sized 128 libraries / 1024 symbols.
