<?php
// Raskell project page.
// Note: GitHub Pages only serves static files - it does not execute PHP.
// This page works on any PHP host (or `php -S localhost:8000`), and the
// same content is mirrored as plain HTML on the gh-pages branch.
header('Content-Type: text/html; charset=utf-8');
?>
<!doctype html>
<html lang="en">
<head>
<meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Raskell</title>
<style>
  :root { color-scheme: light dark; }
  body { font: 17px/1.6 ui-monospace, SFMono-Regular, Menlo, monospace; max-width: 48rem; margin: 4rem auto; padding: 0 1.25rem; }
  h1 { font-size: 2.2rem; margin-bottom: .25rem; }
  h2 { margin-top: 2.5rem; }
  .sub { opacity: .65; margin-top: 0; }
  pre { background: rgba(127,127,127,.12); padding: 1rem; overflow-x: auto; border-radius: 6px; }
  a { text-underline-offset: 3px; }
  footer { margin-top: 4rem; opacity: .6; font-size: .9rem; }
</style>
</head>
<body>
<h1>Raskell</h1>
<p class="sub">A strict functional language with Haskell syntax and Ruby ergonomics, written in Haskell.</p>

<h2>Why</h2>
<p>Haskell is great but comes with friction I didn't want to live with: lazy by
default, a pile of pragmas just to write everyday code, records that need
extensions for dot access, and tooling split across five programs. Raskell is
my attempt at keeping what makes Haskell good &mdash; expressions, pattern
matching, algebraic data &mdash; while making the default experience strict,
simple, and scriptable. It started as RawHaskell; I shortened the name.</p>

<h2>How it works</h2>
<p>Everything in the toolchain is written in Haskell. A source file goes
through a pipeline:</p>
<pre>.rhs / .rk source
  -> Lexer        tokens
  -> Parser       AST
  -> Desugarer    HIR (records, effects, mut lowered)
  -> TypeCheck    unification + effect rows
  -> Backends     GHC Haskell | LIR | C | x86-64 ASM
  -> Compiler     bytecode
  -> Optimize     constant folding, jump threading, dead code
  -> Verify       stack-height and bounds checks
  -> VM           stack machine (with a JIT for hot functions)</pre>
<p>The VM is a straightforward stack machine: instructions like
<code>push_int</code>, <code>add</code>, <code>call</code> operate on a value
stack, with an array of locals per frame. Hot functions get translated to C,
compiled with clang at runtime, loaded with dlopen, and called natively.
Objects (.ro) are my own binary format with sections, symbols and
relocations; a linker merges them into .exe images. There is also an
assembler for the VM's instruction set with binary encoding and decoding.</p>

<h2>Use cases</h2>
<ul>
  <li><strong>Scripting with a functional core.</strong> Short programs,
      data munging, text processing &mdash; with pattern matching and
      comprehensions instead of loops.</li>
  <li><strong>Learning language implementation.</strong> A complete, readable
      pipeline: lexer, parser, HIR, type checker, optimizer, verifier,
      bytecode compiler, VM, JIT, assembler, linker &mdash; all in one repo.</li>
  <li><strong>Embedding and extension.</strong> The VM is small and the
      runtime has region-based memory; it can be embedded behind a C ABI.</li>
  <li><strong>Research on language design.</strong> Record updates,
      effect rows, gradual typing, T ! E unions &mdash; things that are
      awkward to prototype inside GHC.</li>
  <li><strong>Writing bytecode by hand.</strong> The assembler lets you
      write <code>.rasm</code> programs and run them directly.</li>
</ul>

<h2>Try it</h2>
<pre>ghc -O2 -isrc -o rawhaskell-bin src/Main/Main.hs -lssl -lcrypto
./rawhaskell-bin examples/test2.rhs
./rawhaskell-bin --repl</pre>
<pre>fib n = if n &lt; 2 then n else fib (n-1) + fib (n-2)
puts (fib 25)

evens = [x | x &lt;- 1..100, x % 2 == 0]</pre>

<h2>Docs</h2>
<ul>
  <li><a href="https://github.com/gnomegnomeII/raskell#readme">README</a></li>
  <li><a href="https://github.com/gnomegnomeII/raskell/blob/main/docs/LANGUAGE.md">Language reference</a></li>
  <li><a href="https://github.com/gnomegnomeII/raskell/blob/main/docs/BENCHMARKS.md">Benchmarks</a></li>
  <li><a href="https://github.com/gnomegnomeII/raskell">Source on GitHub</a></li>
</ul>

<footer>MIT licensed. This page is a single PHP file; GitHub Pages serves only the static HTML mirror.</footer>
</body>
</html>
