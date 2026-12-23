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

## Classes & Objects

```
class Point
  def init(x, y)
    @x = x
    @y = y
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
p.move(3, 4)
puts p.to_s        -- Point(4, 6)
p.x = 100          -- field assignment
puts p.x
```

Inheritance:

```
class Dog < Animal
  def speak
    "woof"
  end
end
```

`attr name, age` declares field accessors. Bare calls inside methods dispatch
to `self` (`speak` calls `self.speak`).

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
-  !                 unary
**                   power
* / %                multiplicative
+ -                  additive
++ <<                concat
:                    cons
.. ...               ranges
== != < > <= >=      comparison
&&                   and
||                   or
|>                   pipe
$                    application
=  += -= *= %=       assignment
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
`concatMap`, `times2`, `trace`, `assertEq`.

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

## VM Assembly

Raskell's VM has its own assembly language (`.rasm`):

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

```
raskell --run-asm prog.rasm   # execute
raskell --assemble prog.rasm  # disassemble, encode to hex, verify roundtrip
raskell --encode prog.rasm    # print the binary encoding as hex
```

## Toolchain

```bash
raskell file.rhs              # run
raskell --repl                # interactive
raskell --ast file.rhs        # print AST
raskell --hir file.rhs        # print HIR
raskell --typecheck file.rhs  # type/effect check
raskell --ghc file.rhs        # emit GHC Haskell
raskell --lir file.rhs        # emit LIR
raskell --c file.rhs          # emit C
raskell --asm file.rhs        # emit x86-64 assembly
raskell --bc file.rhs         # dump bytecode
raskell build file.rhs        # produce file.ro
raskell --link file.ro        # produce file.exe
raskell file.exe             # run linked image
raskell --exe file.rhs       # native executable (file.native)
raskell --jit file.rhs       # run with the JIT enabled
raskell lsp                 # language server (JSON-RPC over stdio)
raskell init [dir] [name]    # start a project
raskell run                 # run the project entry
raskell check               # type check the project
```
