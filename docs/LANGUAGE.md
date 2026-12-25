# Raskell Language Reference

Raskell (formerly RawHaskell) blends Haskell's expression-oriented syntax with
Ruby's ergonomics. Strict by default, one standardized dialect, no pragma soup.

File extensions: `.rhs`, `.rk` (source), `.ro` (object), `.exe` (linked image).

## Values

| Type | Examples |
|---|---|
| Int | `42`, `0xFF`, `0b1010`, `0o17` |
| Float | `3.14`, `1.0e9` |
| Bool | `true`, `false`, `True`, `False` |
| String | `"hello"`, `'raw'`, `"sum: #{x + 1}"` |
| Symbol | `:name` |
| List | `[1, 2, 3]`, `1..5`, `1...5` |
| Dict | `{"a" => 1}`, `{a: 1, b: 2}` |
| Function | `\x -> x + 1`, `{ |x| x * 2 }` |
| Object | instances created by `Class.new` |
| Nil | `nil`, `null` |

## Bindings

```haskell
x = 41          -- rebindable
y = x + 1
$global = 99    -- global variable
```

## Functions

```haskell
add a b = a + b
fact 0 = 1
fact n = n * fact (n-1)
fib n | n < 2 = n
      | otherwise = fib (n-1) + fib (n-2)
```

Multi-line Ruby-ish form:

```
def greet(name)
  puts "hi #{name}"
end
```

Lambdas: `\x -> x + 1`, `\x y -> x + y`, or blocks `{ |x| x * 2 }`.

Partial application: `inc = add 1` then `inc 5` is `6`.

## Control Flow

```haskell
if x > 0 then "pos" else "neg"
if x > 0
  puts "positive"
else
  puts "not positive"
end

unless ready
  wait
end

case n of
  0 -> "zero"
  1 -> "one"
  _ -> "many"

case
when n > 100 then "big"
when n > 10 then "medium"
else "small"
end
```

Loops:

```haskell
while n > 0
  n = n - 1
end

for x in [1, 2, 3]
  puts x
end

for x <- [1, 2, 3]
  puts x
end
```

Postfix modifiers: `puts x if x > 0`, `wait while busy`, `skip unless ok`.

## Collections & Comprehensions

```haskell
xs = [1, 2, 3, 4, 5]
evens = [x | x <- xs, x % 2 == 0]        -- [2, 4]
squares = [x * x | x <- 1..10]
pairs = [[a, b] | a <- [1, 2], b <- [3, 4]]
```

## Blocks & Methods

```haskell
xs.map { |x| x * 2 }
xs.filter { |x| x > 2 }
xs.reduce { |acc, x| acc + x }
xs.each { |x| puts x }
"hello".upcase
"a b c".split(" ")
[3, 1, 2].sort
{"a" => 1}.keys
```

Method call with no parens works when an argument follows: `xs.map f`.

## Pipelines

```haskell
[1..10] |> map { |x| x * x } |> filter { |x| x > 20 } |> puts
"hello" |> upcase |> puts
```

`$` is function application: `puts $ fib 10`.

`{}` is the empty dict. `not e` is the negation operator (synonym for
`!e`):

```haskell
puts ({})                 -- {}
puts (not (1 in [2]))     -- true
```

A trailing block after a call becomes one of its arguments:
`f "x" { |y| y }` calls `f` with the string and the block.

`?:` is the elvis operator: `a ?: b` is `a` when `a` is not `nil`,
otherwise `b`:

```haskell
puts (nil ?: 5)      -- 5
puts ("x" ?: 7)      -- x
```

## Classes & Objects

Classes are declared with `class ... end`:

```haskell
class Point
  attr label
  def init(x, y)
    @x = x
    @y = y
    @label = "point"
  end
  def move(dx, dy)
    @x = @x + dx
    @y = @y + dy
    self
  end
  def to_s
    "Point(#{@x}, #{@y})"
  end
end

p = Point.new(1, 2)
puts p.move(3, 4).to_s    -- Point(4, 6)
puts p.label             -- point
p.x = 100                -- field assignment
puts p.x                 -- 100
puts Point.class_name    -- Point
```

- `Point.new(args...)` allocates an object and calls `init` with the object
  as `self`. Whatever `init` returns is ignored; `new` returns the object.
- `@x` is an instance variable. Inside a method it means `self.x`, and
  `@x = v` means `self.x = v`.
- `self` is bound in every method, so a method can return it for chaining.
- An object's fields are just a name/value table. Any field can be read or
  written directly (`p.x`, `p.x = 100`), declared or not.
- `attr name, age` declares getter and setter methods for those fields.
- Parens are optional when the arguments are unambiguous: `p.move 10, 20`
  works as well as `p.move(10, 20)`.
- Inside a method, a bare name that isn't a local, global, function or
  builtin falls back to a call on `self`: `hello` means `self.hello`.

```haskell
class Greeter
  def hello
    "hello"
  end
  def greet
    hello ++ "!"
  end
end

puts Greeter.new.greet   -- hello!
```

Methods can also be defined on the class itself. They receive the class as
`self`, so they work as long as they don't touch instance variables:

```haskell
class Math
  def square(n)
    n * n
  end
end
puts Math.square(4)      -- 16
```

`puts p` prints `<Point object>`; `to_s` is an ordinary method you define
and call yourself (`p.to_s`), it isn't used automatically by `puts` or by
string interpolation.

`def x=(v)` is the setter syntax. If the class defines a setter, property
assignment calls it; otherwise the field is written directly:

```haskell
class Box
  def init
    @v = 0
  end
  def v
    @v
  end
  def v=(x)
    @v = x * 10
  end
end

b = Box.new
b.v = 7
puts b.v      -- 70: the setter ran
```

`attr name, age` generates both accessors. Reading an `attr` field that was
never assigned returns `nil`, so `c = Cfg.new` followed by `c.missing` is
`nil`, not an error.

### Inheritance

```haskell
class Animal
  def init(name)
    @name = name
  end
  def speak
    "..."
  end
  def describe
    "#{@name} says #{speak}"
  end
end

class Dog < Animal
  def speak
    "woof"
  end
end

puts Dog.new("Rex").describe   -- Rex says woof
```

`class Dog < Animal` sets `Animal` as the parent. Method and `init` lookup
walk the parent chain, so `Dog.new` uses `Animal`'s `init` and `describe`,
and `speak` is overridden.

Inside a method, `super` calls the same method on the parent class:

```haskell
class Dog < Animal
  def speak
    "woof"
  end
  def describe
    super()          -- "..." + the parent's describe, with @name set
  end
end
```

`super` (no parentheses) forwards the current method's arguments; `super(args)`
passes exactly those. Lookup starts at the parent of the class where the
method was defined, so chains of overrides work. `examples/inherit.rhs` has
the longer version with two subclasses.

## Patterns

Function parameters and case branches destructure:

```haskell
first [x, ...] = x
sumAll [] = 0
sumAll [x, ...rest] = x + sumAll rest
```

## Operators (high to low precedence)

```
.  ()  []            postfix
-  !  ~              unary (negate, not, bitwise complement)
**                   power
* / %                multiplicative
+ -                  additive
& ^ >>               bitwise and, xor, shift right
++ <<                concat (on ints both shift left)
:                    cons
.. ...               ranges
== != < > <= >=      comparison
x in xs, x not in xs membership (lists, strings, dicts)
&&                   and
||                   or
|>                   pipe
$                    application
=  += -= *= %=       assignment
```

`in` and `not in` test membership: lists check elements, strings check
substrings, dicts check keys:

```haskell
puts (2 in [1, 2, 3])        -- true
puts ("ell" in "hello")      -- true
puts ("a" in {a: 1})         -- true
```

## Slices

Indexing with a range takes a slice. Bounds are inclusive and clamp to the
collection; an open end means "from the start" or "to the end":

```haskell
xs = [10, 20, 30, 40]
xs[1..2]        -- [20, 30]
xs[2..]         -- [30, 40]
xs[..1]         -- [10, 20]
"abcdef"[2..]   -- "cdef"
```

## Destructuring assignment

A bracketed list of names on the left of `=` binds each element:

```haskell
[a, b, c] = [10, 20, 30]
[p, q] = [q, p]        -- swap
```

The right side is evaluated once; missing elements bind `nil`.

## Formatting

`sprintf` is printf-style formatting for when interpolation is not enough:

```haskell
sprintf "pi=%.2f pct=%d%%" 3.14159 45   -- "pi=3.14 pct=45%"
sprintf "%05d|%x|%s!" 42 255 "ok"       -- "00042|ff|ok!"
```

Specifiers: `%d %i %u %s %f %e %g %x %X %o %c %%`, with `-`/`0` flags,
width and precision. Bases: `int_of_base "ff" 16` parses, `to_s_base 255 16`
prints (bases 2..36, case-insensitive input).

## Iterating anything

`for` loops and comprehension generators accept lists, strings (characters),
dicts (as `[key, value]` pairs), ranges, and single values:

```haskell
for ch in "abc"
  puts ch
end

for [k, v] in {x: 1, y: 2}
  puts "#{k}=#{v}"
end
```

The conversion is also available directly as `items value`.

## Exceptions

`try ... end` catches a runtime error and binds its message:

```haskell
safeDiv a b =
  try
    if b == 0 then throw "division by zero" else a / b
  catch e
    -1
  end

puts (safeDiv 10 2)   -- 5
puts (safeDiv 10 0)   -- -1
```

`rescue` is a synonym for `catch`, and `begin ... end` is the same block
without the `try` keyword:

```haskell
begin
  raise "raised by raise"
rescue err
  puts err              -- raised by raise
end
```

The handler receives the message as a string. `throw 42` arrives as `"42"`
because the value is shown first, and `raise` is the same as `throw` for a
string message. With no variable after `catch`/`rescue` the message is
bound as `err`. An uncaught throw prints `error: <message>` and exits with
status 1. Nested try blocks work; a throw in a handler is caught by the
next outer block.

## Mutability

Bindings are rebindable with `=` by default. `mut` and `var` declare
locals explicitly, and `:=` assigns in place:

```haskell
countTo n =
  mut total = 0
  for i in 1..n
    total := total + i
  end
  total

puts (countTo 10)   -- 55

x = 10
x := 20             -- := works on plain bindings too
puts x              -- 20
```

`var name = value` is the plain declaration form and `mut name = value`
marks the local mutable. Inside a function body both behave like ordinary
locals. (`+=`, `-=`, `*=`, `%=`, `/=` are shorthand for `x := x op ...`.)
One quirk: at the top level, a `mut`/`var` declaration is not visible to
later top-level statements until it has been assigned again (with `=` or
`:=`); inside a function it works as you'd expect.

Refs are explicit mutable cells, and can be shared with closures:

```haskell
r = ref 10
puts (deref r)     -- 10
set_ref r 99
puts (deref r)     -- 99

bump = { |r| set_ref r (deref r + 1) }
bump r
bump r
puts (deref r)     -- 101
```

## Comments

```haskell
# Ruby style
-- Haskell style
=begin
block comment
=end
```

## Standard Prelude

Loaded automatically: `identity`, `const`, `flip`, `compose`, `curry2`,
`uncurry2`, `even`, `odd`, `inc`, `dec`, `negate`, `isEmpty`, `notEmpty`,
`repeat`, `countIf`, `sumBy`, `group2`, `pairs`, `fst`, `snd`, `swap`, `maybe`,
`defaultTo`, `between`, `sign`, `avg`, `median`, `enumerate`, `anyNil`,
`concatMap`, `times2`, `trace`, `assertEq`, `apply`, `foldr`, `scanl`,
`takeWhile`, `dropWhile`, `iterate`, `filterMap`, `mapWithIndex`, `words`,
`unwords`, `lines`, `unlines`, `capitalize`, `mapValues`, `lcm`, `factorial`,
`isPrime`, `primes`, `clampTo`, `roundTo`, `minOf`, `maxOf`, `sortDesc`,
`padLeft`, `padRight`, `spaces`.

## Packages

The `stdlib/` directory ships Raskell-source packages loaded with
`import ../stdlib/name`:

| package | contents |
|---|---|
| `json` | `json_parse`, `json_encode` |
| `strutil` | casing, padding, splitting helpers |
| `list` | safe head/tail, chunking, windows, zips |
| `math` | constants, trig/log series, floor/ceil div, primes |
| `matrix` | transpose, multiply, determinant, row echelon |
| `stats` | mean, variance, quantiles, correlation, linreg, histograms |
| `ai` | chat-request building, embeddings helpers, prompt utilities |
| `quantum` | qubit states, gates, Bell pairs, Grover, QFT, measurement |

## Modules

```
# src/Math.rhs
module Math

square x = x * x
```

```
# src/App.rhs
module App
import Math

puts (square 5)
```

`import Name` resolves `Name.rhs`, `Name.rk`, `Name/Main.rhs` or
`Name/mod.rhs` relative to the importing file. Imports are transitive and
duplicates are loaded once.

## Laziness (opt-in)

```haskell
thunk = lazy (expensive 42)
value = force thunk
```

Strict by default; `lazy` wraps an expression in a thunk, `force` runs it.

## Concurrency & Distribution

`spawn` runs a function on another thread, `await` waits for it, and
channels pass values between threads:

```haskell
ch = channel()
w = spawn { send ch (41 + 1) }
puts (recv ch)     -- 42
puts (await w)     -- 42
```

`raskell serve [port]` starts an eval node and
`remote_eval host port source` runs a source string on it. See
[CONCURRENCY.md](CONCURRENCY.md) for threads, channels, the node protocol,
and what values can cross a process boundary.

## VM Assembly

Raskell's VM has its own assembly language (`.rasm`). One instruction per
line; `#` starts a comment (a line whose first non-space character is `;`
is skipped too). Strings are quoted, and labels are plain names used as
jump targets:

```
# hello from the Raskell assembler
push_str "hello from rasm"
write 1
push_int 1
push_int 2
add
write 1
push_nil
return
```

A loop, summing 1..10:

```
# sum of 1..10
push_int 0
store_local 0
push_int 1
store_local 1
label loop
load_local 1
push_int 10
le
jump_if_false done
load_local 0
load_local 1
add
store_local 0
load_local 1
push_int 1
add
store_local 1
jump loop
label done
load_local 0
write 1
push_nil
return
```

The instruction set, grouped roughly:

| group | instructions |
|---|---|
| constants | `push_int n`, `push_float d`, `push_str "s"`, `push_sym s`, `push_bool b`, `push_nil`, `push_func n`, `push_builtin n`, `push_closure n k` |
| variables | `load_local n`, `store_local n`, `load_local_ref n`, `load_capture n`, `store_capture n`, `load_capture_ref n`, `load_global n`, `store_global n`, `box_local n`, `make_cell_local n`, `prepend_local n` |
| stack | `pop`, `dup`, `swap` |
| calls | `call n`, `tail_call n`, `return` |
| jumps | `label name`, `jump name`, `jump_if_false name`, `jump_if_true name` |
| arithmetic | `add`, `sub`, `mul`, `div`, `mod`, `pow`, `neg` |
| comparison | `eq`, `ne`, `lt`, `gt`, `le`, `ge` |
| logic | `not` |
| lists & dicts | `make_list n`, `make_dict n`, `index`, `store_index`, `head`, `tail`, `length`, `reverse_list`, `range b`, `list_len_eq n`, `list_len_at_least n`, `slice_from n`, `is_nonempty` |
| strings | `concat`, `to_s` |
| output | `write n`, `write0 n` |
| methods | `method "name" n` |
| refs | `deref` |
| errors | `fail "message"` |

`write n` prints the top `n` values on one line, space separated, with a
newline; `write0 n` is the same without the newline. `--run-asm` executes a
file with a fresh VM (64 local slots).

```
raskell --run-asm prog.rasm   # execute
raskell --assemble prog.rasm  # disassemble, encode to hex, verify roundtrip
raskell --encode prog.rasm    # print the binary encoding as hex
```

`examples/asm/hello.rasm` and `examples/asm/sum.rasm` are the two files
above; the sum one prints `55`.

## Toolchain

```bash
raskell file.rhs              # run
raskell --repl                # interactive
raskell --eval '<source>'      # run a source string
raskell -                     # read a program from stdin
raskell --ast file.rhs        # print AST
raskell --hir file.rhs        # print HIR
raskell --typecheck file.rhs  # type/effect check
raskell --tokens file.rhs     # dump lexer tokens
raskell --verify file.rhs     # verify the generated bytecode
raskell --regs file.rhs       # show lowered virtual/physical registers
raskell --ghc file.rhs        # emit GHC Haskell
raskell --lir file.rhs        # emit LIR
raskell --c file.rhs          # emit C
raskell --asm file.rhs        # emit x86-64 assembly
raskell --bc file.rhs         # dump bytecode
raskell stats file.rhs        # AST statistics
raskell lint file.rhs         # static checks
raskell build file.rhs        # produce file.ro
raskell --link file.ro        # produce file.exe
raskell file.exe             # run linked image
raskell --exe file.rhs       # native executable (file.native)
raskell --jit file.rhs       # run with the JIT enabled
raskell lsp                 # language server (JSON-RPC over stdio)
raskell web [port]          # web IDE (default 8080)
raskell serve [port]        # eval node for remote_eval (default 7070)
raskell init [dir] [name]    # start a project
raskell run                 # run the project entry
raskell check               # type check the project
```

### Handles: regions, arrays, buffers, I/O, FFI

Both implementations ship a systems layer with explicit lifetimes and a C
FFI. The short version:

```haskell
reg = region_new()
p = region_alloc reg 4096
a = arr_new()
arr_push a 10
buf = strbuf_new()
strbuf_push buf "hi"
f = io_open "log.txt" "w"
io_write f "entry\n"
io_close f
lib = ffi_lib "./libmylib.so"
sq = ffi_sym lib "rs_square"
puts (ffi_call sq "i)i" [7])
puts (mem_stats()).regions
```

The full rules - lifetimes, the allocator hook (`set_alloc_hook`), signature
strings, and the value representation - are in
[MEMORY.md](MEMORY.md) and [ABI.md](ABI.md).

### Native compiler (C)

`native/` contains a second implementation of the compiler written in C99.
It parses the same language, then emits C with an embedded runtime and
invokes a C compiler:

```bash
raskellcc app.rhs                                # host target: app.out / app.exe
raskellcc app.rhs --target linux --arch aarch64
raskellcc app.rhs --target macos --arch arm64
raskellcc app.rhs --target windows --arch x86_64
raskellcc app.rhs --emit-c -o app.c              # just the generated C
```

Output naming follows the target: `linux` and `macos` produce `<stem>.out`,
`windows` produces `<stem>.exe`; `--cc` chooses the compiler driver and
`--keep-c` keeps the intermediate file. Libraries (pthreads/Winsock,
sqlite3, OpenSSL) are linked per target.

The editor setups, the language server's capabilities, and the web IDE are
described in [EDITORS.md](EDITORS.md).

## Block Composition & Dynamic Ergonomics

### Prelude: composition helpers

A `{ ... }` block in expression position is a closure value: it is passed
to higher-order functions rather than executed in place. The helpers below
wrap that convention into point-free composition:

- `pipe f g` — left-to-right composition: `(pipe f g) x` is `g (f x)`.
  (`compose` remains right-to-left.)
- `pipe2 f g x` — the same composition applied directly: `g (f x)`.
- `tap f x` — evaluate `f x` for its effect, then return `x`.
- `juxt f g x` — `[f x, g x]`.
- `applyN f n x` — apply `f` to `x` exactly `n` times (`n >= 0`).
- `twice f` — `{ |x| f (f x) }`; call as `((twice f) x)`.
- `once x` — alias for `identity`.
- `ifNot p a b` — `b` when `p`, otherwise `a`.
- `applyIf p f x` — when `p`, evaluate `f x` and return `x`; otherwise
  return `x` without calling `f`.
- `applyUnless p f x` — inverse of `applyIf`: `f x` runs only when `p`
  is false.

`when` and `unless` are reserved keywords, hence the `applyIf` /
`applyUnless` names; `flip` already covers argument flipping. `trace` and
`assertEq` are implemented with `let` bindings so their side effects run
before the value is returned.

```haskell
dbl = { |x| x * 2 }
puts ((pipe inc dbl) 5)          # 12
puts (tap { |v| puts v } 7)      # prints 7, yields 7
puts (juxt inc dbl 4)            # [5, 8]
puts (applyN dbl 4 1)            # 16
puts ((twice inc) 10)            # 12
puts (applyIf false inc 5)       # 5, inc not called
```

### Package `dyn`: classes at runtime

`stdlib/dyn.rhs` exposes the class machinery to Raskell-level code. A
class is a dict with `__class => true`; instances are created with
`cls.new(args)` and an `init` method runs on creation. Methods receive
`self` as their first argument and reach fields through
`self.__field_x()` / `self.__setfield_x(v)`.

- `is_class?(x)` — true when `x` is a class dict.
- `is_object?(x)` — true for class instances.
- `class_name_of(obj)` — the instance's immediate class name
  (`"Point"`); throws for non-instances. It does not walk the ancestor
  chain.
- `dyn_class(name, methods)` — build a class from `[name, block]` pairs.
- `dyn_class_extends(name, parent, methods)` — same, with a superclass;
  method lookup walks `__parent`.
- `with_methods(d, methods)` — a dict record extended with block entries;
  `d.field` reads fields and `f = d.method` fetches a block to call.
- `class_methods(cls)` — the class's own method and attribute names
  (excluding `__class`, `__name`, `__parent`), in definition order.
- `parent_class(cls)` — the superclass dict, or `nil`.
- `class_ancestors(cls)` — ancestor class names, nearest first.
- `class_has_method?(cls, name)` — whether the class or any ancestor
  defines `name`.

```haskell
import ../stdlib/dyn

counterCls = dyn_class("Counter", [["init", { |self, v| self.__setfield_n(v) }], ["n", { |self| self.__field_n() }], ["inc", { |self| self.__setfield_n(self.__field_n() + 1) }]])
c = counterCls.new(10)
c.inc()
puts c.n()                        # 11
puts class_name_of(c)             # Counter
cm = class_methods(counterCls)
puts cm.join(",")                 # init,n,inc

baseCls = dyn_class("Base", [["who", { |self| "base" }]])
childCls = dyn_class_extends("Child", baseCls, [["who2", { |self| "child" }]])
ch = childCls.new()
puts ch.who()                     # base
ac = class_ancestors(childCls)
puts ac.join(",")                 # Base
puts (class_has_method?(childCls, "who"))    # true
```
