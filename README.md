# sml-lisp

[![CI](https://github.com/sjqtentacles/sml-lisp/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-lisp/actions/workflows/ci.yml)

A small, functional Scheme interpreter written in Standard ML.

`sml-lisp` is a compact Lisp/Scheme evaluator: a hand-written s-expression
reader plus a lexically scoped evaluator with first-class closures,
arbitrary-precision integers, and **proper tail calls** (tail-recursive loops
run in constant stack space, so they don't overflow).

## Features

- Arbitrary-precision integers via `IntInf` (e.g. `2^100` is exact).
- Lexical scoping and first-class closures that capture their environment.
- Special forms: `quote` (and `'` sugar), `if`, `cond`, `and`, `or`,
  `lambda`, `define` (value and `(define (f x) ...)` function sugar), `let`,
  `letrec`, `begin`.
- Primitives: `+ - * div mod = < > <= >= cons car cdr null? pair? list not eq?`.
- Proper tail calls: `if`, `cond`, `begin`, `and`, `or`, and lambda bodies all
  evaluate their tail sub-expression in constant stack.
- Lexical scope covers keywords too: a parameter named `and` hides the special
  form.
- `eq?` compares pairs by identity: `(eq? x x)` is `#t`, and two calls of
  `list` give different pairs.
- Negative integers print with `-`; `-7`, `~7` and `+7` are all read.
- `;` line comments and `"..."` string literals with escapes.
- Robust reader: malformed numeric-looking tokens (e.g. a lone `-` or `+`,
  `-a`, `5x`) fall back to symbols rather than raising; numeric conversion is
  total (no unchecked `valOf`/`String.extract` on the parse path).

## Portability

Pure Standard ML using only the Basis library. Verified on:

- **MLton**
- **Poly/ML**

Tail-call behavior is exercised by the test suite (100k- and 200k-deep
tail-recursive loops complete without stack overflow on both compilers).

## Building and testing

```sh
make test        # build + run the suite under MLton (default)
make test-poly   # run the suite under Poly/ML
make all-tests   # run under both
make clean
```

## Installing with smlpkg

`sml-lisp` follows the conventions of the
[`smlpkg`](https://github.com/diku-dk/smlpkg) package manager. Packages are
referenced directly by their git URL:

```sh
smlpkg add github.com/sjqtentacles/sml-lisp
smlpkg sync
```

This downloads the library into `lib/github.com/sjqtentacles/sml-lisp/`.
Reference it from your own `.mlb` with a relative path to `lisp.mlb`:

```
lib/github.com/sjqtentacles/sml-lisp/lisp.mlb
```

For Poly/ML, `use` the sources in order:

```sml
use "lib/github.com/sjqtentacles/sml-lisp/lisp.sig";
use "lib/github.com/sjqtentacles/sml-lisp/lisp.sml";
```

## Usage

`run` reads a whole program and returns the printed value of the last form:

```sml
Lisp.run "(define (fact n) (if (= n 0) 1 (* n (fact (- n 1))))) (fact 20)"
(* "2432902008176640000" *)

Lisp.run
  "(letrec ((even? (lambda (n) (if (= n 0) #t (odd? (- n 1)))))         \
  \         (odd?  (lambda (n) (if (= n 0) #f (even? (- n 1))))))        \
  \  (even? 1000000))"
(* "#t"  -- runs in constant stack thanks to proper tail calls *)
```

Lower-level use of the reader and evaluator:

```sml
val v   = Lisp.read "(+ 1 2)"          (* a parsed datum *)
val env = Lisp.baseEnv ()              (* primitives bound *)
val r   = Lisp.eval (v, env)           (* Lisp.Int 3 *)
val s   = Lisp.print r                 (* "3" *)
```

## API

- `read : string -> value`     parse exactly one datum
- `readAll : string -> value list`  parse a whole program
- `print : value -> string`    render a value as s-expression text
- `cons : value * value -> value`  a new pair; match one with `Cons (ref a, ref d)`
- `baseEnv : unit -> env`      fresh global env with primitives
- `eval : value * env -> value`  evaluate (proper tail calls)
- `run : string -> string`     read + eval a program, return last result
- `exception LispError of string`

## Example

`make example` builds and runs [`examples/demo.sml`](examples/demo.sml), which
runs a few small Scheme programs (bignum arithmetic, a recursive `define`,
list operations), round-trips a literal through `read`/`print`, and drives
`eval` directly against a shared `baseEnv` (output is byte-identical under
MLton and Poly/ML):

```
sml-lisp demo
arithmetic:
  (+ 1 2 3)               = 6
  (* (+ 1 2) (- 10 4))    = 18
define + recursion:
  factorial 10            = 3628800
list operations:
  (list 1 2 3)            = (1 2 3)
  (car (cdr '(a b c)))    = b
read/print round trip:
  '(1 2 3)                 -> (quote (1 2 3))
  #t                       -> #t
direct eval against baseEnv:
  (define pi-ish 3)       = pi-ish
  (* pi-ish pi-ish)       = 9
```

## Project layout

```
sml.pkg                                       smlpkg manifest
Makefile                                      build + test
lib/github.com/sjqtentacles/sml-lisp/
  lisp.sig                                    the LISP signature
  lisp.sml                                    reader + evaluator
  lisp.mlb                                    MLB for consumers
test/
  test.mlb                                    test basis (MLton)
  test.sml                                    assertion suite
.github/workflows/ci.yml                      CI (MLton + Poly/ML)
```

## License

MIT. See [LICENSE](LICENSE).
