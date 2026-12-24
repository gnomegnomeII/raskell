# Memory & Lifetime Management

Raskell programs don't manage memory by hand. The runtime owns a tracing-free
value model: every `RsValue` is a tagged struct, strings and collections are
reference-counted by nothing and collected by nothing - generated programs
allocate through `malloc` and the process frees everything at exit. For
long-running embedded use, the systems layer gives you explicit control.

## The default model

- Values are immutable. Ints, floats, bools, strings, symbols, lists, dicts,
  functions and objects are ordinary values; "mutating" a list makes a copy.
- The only mutable state in the language itself is:
  - rebindable locals (`x = ...`, `mut`/`:=`),
  - refs (`ref`, `deref`, `set_ref`) - explicit mutable cells that closures
    can share,
  - object fields (`obj.field = v`).
- Assignment inside a function creates a fresh binding; it never writes a
  global or a prelude function.

## Handles: explicit lifetimes

The `native/` runtime and the VM expose the same handle-based API for when
you need allocation you can reason about. A handle is an integer that refers
to runtime-owned storage; each handle kind has its own table.

### Regions

A region is an arena: allocate into it, free everything at once.

```haskell
reg = region_new()
p = region_alloc reg 4096        -- returns the address as an Int
puts (region_bytes reg)          -- 4096
region_free reg                  -- frees every block in the region
puts (region_bytes reg)          -- 0
```

- `region_new()` - allocate a region, returns a handle.
- `region_alloc reg size` - allocate `size` bytes inside the region, returns
  the address as an `Int`. The block is freed by `region_free`.
- `region_free reg` - free all blocks; the region stays usable.
- `region_bytes reg` - live bytes currently charged to the region.

Region memory is not garbage collected and not scanned - it is raw bytes for
passing to FFI functions, building buffers, or scratch space.

### Mutable arrays

```haskell
a = arr_new()
arr_push a 10
arr_push a 20
arr_set a 0 99
arr_get a 0          -- 99
arr_len a            -- 2
arr_pop a            -- 20
arr_to_list a        -- [99]
xs = arr_from_list [1, 2, 3]
```

Arrays grow by doubling. They hold any Raskell values, including handles and
closures. `arr_get`/`arr_set` throw on out-of-range indices.

### String buffers

```haskell
buf = strbuf_new()
strbuf_push buf "hello, "
strbuf_push buf "world"
strbuf_str buf       -- "hello, world"
strbuf_len buf       -- 12
```

Appending amortizes to O(1); the buffer doubles its storage when it fills.

## The allocator hook

`set_alloc_hook` installs a function the runtime calls on every public
allocation event - region blocks, array growth, string-buffer growth:

```haskell
seen = arr_new()
set_alloc_hook { |kind, n| arr_push seen [kind, n] }
r = region_new()
region_alloc r 32
set_alloc_hook nil
arr_to_list seen     -- [["region", 32]]
```

The hook receives the kind (`"region"`, `"array"`, `"strbuf"`) and the byte
count. While the hook runs, allocation events are suppressed, so a hook that
allocates cannot recurse. Passing `nil` removes the hook.

`mem_stats()` reports counters as a dict: `allocs` and `bytes` (process-wide
allocation totals), plus live handle counts under `regions`, `strbufs`,
`arrays`, `io`, `ffi_libs` and `ffi_syms`. The `allocs`/`bytes` numbers are
implementation-specific - the VM and the native runtime allocate differently
- so programs that must behave identically on both should only depend on the
handle counts.

## Lifetime rules, summarized

1. Ordinary values live as long as the bindings that reference them; there
   is no manual free and no cycle problem (nothing is reclaimed eagerly, the
   process exit reclaims everything).
2. Handles own storage until you free it: `region_free`, `io_close`,
   `ffi_close`. Handle tables are finite (1024 regions/arrays/strbufs, 256
   I/O streams, 128 libraries), so closing what you finish with matters in
   long runs.
3. Addresses (`region_alloc`, FFI pointers) are plain integers - losing them
   leaks the block until `region_free`.
4. The allocator hook observes public allocations only; internal runtime
   allocations never trigger it.
