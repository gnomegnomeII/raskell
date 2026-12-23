# Concurrency and distribution

Threads, channels, and a little eval node. The runtime pieces live in
`src/VM/VM.hs` and the node in `src/Distributed/Node.hs`.

## Threads

`spawn` takes a function (usually a block), runs it on a new thread, and
returns an integer handle. `await` blocks until that thread finishes and
returns its result:

```haskell
w = spawn { 6 * 7 }
puts (await w)     -- 42
```

- The result is consumed once. Awaiting the same handle a second time
  deadlocks (GHC detects it and aborts with "thread blocked indefinitely
  in an MVar operation").
- If the thread throws, the exception is swallowed and `await` returns
  `nil`. Thread errors do not propagate to the caller.

## Channels

`channel()` creates a FIFO channel and returns an integer handle. `send ch
v` appends a value and returns it; `recv ch` blocks until a value is
available:

```haskell
ch = channel()
w = spawn { send ch (41 + 1) }
puts (recv ch)     -- 42
puts (await w)     -- 42
```

Channels are unbounded, so `send` never blocks. There is no `select`,
timeout, or close. Handles are plain ints: they can be stored in lists and
dicts, but they only mean something in the process that created them.

## Worked example: fan out, gather, sort

Four workers square a number and send it back; the main thread receives
four results and sorts them so the output is deterministic:

```haskell
results = channel()
workers = [spawn { send results (i * i) } | i <- 1..4]
squares = [recv results | _ <- 1..4]
for s in sort squares
  puts s
end
```

```
1
4
9
16
```

The receive order is completion order, not spawn order, which is why the
example sorts.

## Distributed execution

### The node

```bash
raskell serve          # listens on 127.0.0.1:7070
raskell serve 7071     # or another port
```

`serve` binds to `127.0.0.1` only, prints
`Raskell node listening on 127.0.0.1:<port>`, and handles one connection
at a time. Each request is evaluated in a fresh session with the standard
prelude loaded, so definitions, globals and `mut` state do not carry over
between calls.

### Calling it

```haskell
puts (remote_eval "127.0.0.1" 7070 "1 + 2")   -- 3
```

The second argument is the port. The third is the whole program as a
string, so quoting gets hairy; a simple expression is easiest. The result
comes back marshaled (see below), so it can be a list or dict too.

If the remote source fails to compile, the node calls `exitFailure` and
the node process dies. A runtime error closes the connection, and the
caller sees an unmarshal error rather than the original message.

### Wire protocol

Both directions are `4-byte big-endian length` followed by that many
bytes:

- request: the length, then the source text (one byte per character)
- response: the length, then the marshaled result value

### The value codec

`marshal v` returns a string of bytes; `unmarshal s` rebuilds the value.
The node uses the same codec for results. Tags, in order:

| tag | value | | tag | value |
|---|---|---|---|---|
| 0 | Int | | 7 | Function |
| 1 | Float | | 8 | Builtin |
| 2 | Bool | | 9 | Partial application |
| 3 | String | | 10 | Object |
| 4 | Symbol | | 11 | Cell (ref) |
| 5 | List | | 12 | Nil |
| 6 | Dict | | | |

Ints and floats are 8-byte little-endian, strings are a length plus bytes,
lists and dicts are a count plus elements, and nesting is capped at depth
512.

What survives a round trip: `nil`, ints, floats, bools, strings, symbols,
lists and dicts.

```haskell
x = {a: [1, 2.5, "s", :sym], b: true, c: nil}
y = unmarshal (marshal x)
puts y
```

```
{:a=>[1, 2.5, "s", :sym], :b=>true, :c=>nil}
```

What doesn't: objects and refs/cells are written as a bare tag that
`unmarshal` rejects.

```haskell
r = ref 1
unmarshal (marshal r)
```

```
error: unmarshal error at 1: unmarshal: unsupported value tag 11 (objects and refs are not serializable)
```

(tag 10 is the object version of the same error). Functions, builtins and
partial applications do encode - a code index plus captured values - but
the index only means something in the same process image, so don't count
on them across a node.

### Known rough edge

The node reads the 4-byte length and then the payload in separate reads,
but `readExactly` can consume more bytes than the length asked for. When
the length and the source arrive in one TCP segment, the node computes a
bogus length and waits forever. In local testing `remote_eval` hung about
half the time; a retry often gets through. I left the source alone and
documented it instead.
