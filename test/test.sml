(* Tests for sml-lisp, standardized on the shared sml-test Harness. *)

structure Tests =
struct
  open Harness

structure L = Lisp

(* run a program and compare its printed result *)
fun evalsTo (src, expected) =
    (L.run src = expected) handle L.LispError _ => false

fun raisesError src =
    (ignore (L.run src); false) handle L.LispError _ => true

(* A malformed numeric-looking token must reach the reader's documented
   fallback (read as a symbol) without raising a partial-op exception such as
   Subscript (too-short token in String.extract) or Option (valOf on a failed
   IntInf.fromString). LispError is a legitimate reader outcome and is allowed;
   Subscript/Option are the bug we are guarding against. *)
fun readsWithoutPartialRaise src =
    (ignore (L.read src); true)
    handle Subscript => false
         | Option => false
         | L.LispError _ => true

(* read a token and return its printed form, surfacing Subscript/Option as a
   distinguishable string so the assertion can pin down the documented result *)
fun readPrints src =
    L.print (L.read src)
    handle Subscript => "<<Subscript>>"
         | Option => "<<Option>>"

fun run () =
  let
    (* reader / printer round-trips *)
    val () = check "read int" (L.print (L.read "42") = "42")
    val () = check "read negative ~" (L.print (L.read "~7") = "-7")
    val () = check "read negative -" (L.print (L.read "-7") = "-7")
    val () = check "read symbol" (L.print (L.read "foo") = "foo")
    val () = check "read list" (L.print (L.read "(1 2 3)") = "(1 2 3)")
    val () = check "read nested" (L.print (L.read "(a (b c) d)") = "(a (b c) d)")
    val () = check "read quote sugar" (L.print (L.read "'x") = "(quote x)")
    val () = check "read #t/#f" (L.print (L.read "#t") = "#t")

    (* arithmetic with bignums *)
    val () = check "add" (evalsTo ("(+ 1 2 3)", "6"))
    val () = check "sub" (evalsTo ("(- 10 3 2)", "5"))
    val () = check "mul" (evalsTo ("(* 2 3 4)", "24"))
    val () = check "div" (evalsTo ("(div 20 4)", "5"))
    val () = check "nested arith" (evalsTo ("(+ (* 2 3) (- 10 4))", "12"))
    val () = check "bignum 2^100"
                   (evalsTo ("(letrec ((p (lambda (b e) (if (= e 0) 1 (* b (p b (- e 1))))))) (p 2 100))",
                             "1267650600228229401496703205376"))

    (* comparisons / booleans *)
    val () = check "less true" (evalsTo ("(< 1 2 3)", "#t"))
    val () = check "less false" (evalsTo ("(< 1 3 2)", "#f"))
    val () = check "eq numbers" (evalsTo ("(= 5 5)", "#t"))
    val () = check "not" (evalsTo ("(not #f)", "#t"))

    (* if / cond *)
    val () = check "if true" (evalsTo ("(if #t 1 2)", "1"))
    val () = check "if false" (evalsTo ("(if #f 1 2)", "2"))
    val () = check "if non-bool truthy" (evalsTo ("(if 0 1 2)", "1"))
    val () = check "cond first match" (evalsTo ("(cond (#f 1) (#t 2) (else 3))", "2"))
    val () = check "cond else" (evalsTo ("(cond (#f 1) (#f 2) (else 3))", "3"))

    (* and / or short-circuit *)
    val () = check "and all true returns last" (evalsTo ("(and 1 2 3)", "3"))
    val () = check "and short circuits" (evalsTo ("(and #f (car 5))", "#f"))
    val () = check "or returns first truthy" (evalsTo ("(or #f 7 8)", "7"))
    val () = check "or all false" (evalsTo ("(or #f #f)", "#f"))

    (* quote *)
    val () = check "quote list" (evalsTo ("'(1 2 3)", "(1 2 3)"))
    val () = check "quote symbol" (evalsTo ("'hello", "hello"))

    (* lists *)
    val () = check "cons/car/cdr"
                   (evalsTo ("(car (cdr (cons 1 (cons 2 (quote ())))))", "2"))
    val () = check "list builtin" (evalsTo ("(list 1 2 3)", "(1 2 3)"))
    val () = check "null? empty" (evalsTo ("(null? (quote ()))", "#t"))
    val () = check "null? nonempty" (evalsTo ("(null? (list 1))", "#f"))

    (* define + closures capturing environment *)
    val () = check "define and use"
                   (evalsTo ("(define x 10) (define y 32) (+ x y)", "42"))
    val () = check "define function sugar"
                   (evalsTo ("(define (sq n) (* n n)) (sq 9)", "81"))
    val () = check "closure captures env"
                   (evalsTo ("(define (adder n) (lambda (x) (+ x n))) (define add5 (adder 5)) (add5 100)",
                             "105"))
    val () = check "let binds locally"
                   (evalsTo ("(let ((a 3) (b 4)) (+ (* a a) (* b b)))", "25"))

    (* factorial = 120 *)
    val () = check "factorial 5 = 120"
                   (evalsTo ("(define (fact n) (if (= n 0) 1 (* n (fact (- n 1))))) (fact 5)",
                             "120"))

    (* letrec mutual recursion: even?/odd? *)
    val mutual =
        "(letrec ((even? (lambda (n) (if (= n 0) #t (odd? (- n 1))))) " ^
        "         (odd?  (lambda (n) (if (= n 0) #f (even? (- n 1)))))) " ^
        "  (list (even? 10) (odd? 10) (even? 7)))"
    val () = check "letrec mutual recursion even?/odd?"
                   (evalsTo (mutual, "(#t #f #f)"))

    (* PROPER TAIL CALLS: a 100k-deep tail-recursive loop must not overflow *)
    val tailLoop =
        "(define (loop i acc) (if (= i 0) acc (loop (- i 1) (+ acc 1)))) " ^
        "(loop 100000 0)"
    val () = check "100k tail-recursive loop (no stack overflow)"
                   (evalsTo (tailLoop, "100000"))

    (* tail position inside cond/begin/and/or also loops in constant stack *)
    val tailCond =
        "(define (count i) (cond ((= i 0) (quote done)) (else (count (- i 1))))) " ^
        "(count 200000)"
    val () = check "200k tail loop via cond"
                   (evalsTo (tailCond, "done"))

    (* error cases *)
    val () = check "unbound variable errors" (raisesError "nope")
    val () = check "arity mismatch errors"
                   (raisesError "(define (f a b) (+ a b)) (f 1)")
    val () = check "calling non-function errors" (raisesError "(5 6)")
    val () = check "car of non-pair errors" (raisesError "(car 3)")

    (* empty program *)
    val () = check "empty program -> empty string" (L.run "   " = "")
    val () = check "comments are ignored"
                   (evalsTo ("; a comment\n(+ 1 2) ; trailing\n", "3"))

    (* robustness: malformed numeric-looking tokens must NOT crash the reader
       with Subscript/Option; they fall back to the documented result (a symbol) *)
    val () = check "read lone '-' does not raise Subscript/Option"
                   (readsWithoutPartialRaise "-")
    val () = check "read lone '+' does not raise Subscript/Option"
                   (readsWithoutPartialRaise "+")
    val () = check "read '-' falls back to symbol" (readPrints "-" = "-")
    val () = check "read '+' falls back to symbol" (readPrints "+" = "+")
    val () = check "read '-a' falls back to symbol" (readPrints "-a" = "-a")
    val () = check "read '-12x' falls back to symbol" (readPrints "-12x" = "-12x")
    val () = check "read '+5' is an integer" (readPrints "+5" = "5")
    val () = check "read '5x' falls back to symbol" (readPrints "5x" = "5x")
    (* valid negatives still read as integers (behavior unchanged) *)
    val () = check "read '-123' still reads as integer" (readPrints "-123" = "-123")

    (* arbitrary precision: a 40-digit literal reads losslessly as the exact
       IntInf value (locks in unbounded integers; must never overflow) *)
    val bigStr = "1234567890123456789012345678901234567890"
    val negBigStr = "-1234567890123456789012345678901234567890"
    val () = check "read 40-digit int is lossless"
                   (readPrints bigStr = bigStr)
    val () = check "read 40-digit int equals exact IntInf"
                   (case L.read bigStr of
                        L.Int n => n = valOf (IntInf.fromString bigStr)
                      | _ => false)
    val () = check "read negative 40-digit int is lossless"
                   (readPrints negBigStr = negBigStr)
    val () = check "eval 40-digit int round-trips"
                   (evalsTo (bigStr, bigStr))

    (* a LispError, and nothing else, for a bad call *)
    fun lispError src =
        (ignore (L.run src); false) handle L.LispError _ => true | _ => false

    (* one-argument - and div; zero divisors *)
    val () = check "unary minus" (evalsTo ("(- 5)", "-5"))
    val () = check "unary minus of a negative" (evalsTo ("(- -5)", "5"))
    val () = check "minus without arguments errors" (lispError "(-)")
    val () = check "one-argument div errors" (lispError "(div 5)")
    val () = check "div folds left" (evalsTo ("(div 100 5 2)", "10"))
    val () = check "div by zero errors" (lispError "(div 1 0)")
    val () = check "div by a later zero errors" (lispError "(div 8 2 0)")
    val () = check "mod by zero errors" (lispError "(mod 1 0)")
    val () = check "mod" (evalsTo ("(mod 7 2)", "1"))

    (* dotted pairs *)
    fun prints src = L.print (L.read src) handle L.LispError _ => "<<LispError>>"
    fun rejects src = (ignore (L.read src); false) handle L.LispError _ => true
    val () = check "cdr of a dotted pair" (evalsTo ("(cdr '(1 . 2))", "2"))
    val () = check "dotted pair reads as Cons"
                   (case L.read (L.print (L.cons (L.Int 1, L.Int 2))) of
                        L.Cons (ref (L.Int a), ref (L.Int b)) => a = 1 andalso b = 2
                      | _ => false)
    val () = check "improper list" (prints "(a b . c)" = "(a b . c)")
    val () = check "dotted tail that is a list" (prints "(a . (b c))" = "(a b c)")
    val () = check "dotted tail that is ()" (prints "(a . ())" = "(a)")
    val () = check "( . a) is rejected" (rejects "( . a)")
    val () = check "(a .) is rejected" (rejects "(a .)")
    val () = check "(a . b c) is rejected" (rejects "(a . b c)")
    val () = check "(a . . b) is rejected" (rejects "(a . . b)")
    val () = check "(a . b is rejected" (rejects "(a . b")
    val () = check "lone . is rejected" (rejects ".")
    val () = check "a dot inside a token is part of it"
                   (prints "(1 .5 ... a.b)" = "(1 .5 ... a.b)")

    (* printed strings read back *)
    fun strRoundTrips s =
        (case L.read (L.print (L.Str s)) of L.Str s' => s' = s | _ => false)
        handle L.LispError _ => false
    val () = check "print escapes a quote" (L.print (L.Str "a\"b") = "\"a\\\"b\"")
    val () = check "print escapes newline and tab"
                   (L.print (L.Str "a\nb\t") = "\"a\\nb\\t\"")
    val () = check "string round-trips"
                   (List.all strRoundTrips ["", "plain", "a\"b", "\\", "a\\", "\\n", "x\ny\tz"])

    (* a cond clause without a body yields its test value *)
    val () = check "cond clause without body" (evalsTo ("(cond (5))", "5"))
    val () = check "cond clause without body, false test"
                   (evalsTo ("(cond (#f) ((+ 1 2)) (else 9))", "3"))

    (* signs *)
    val () = check "negative result" (evalsTo ("(- 3 10)", "-7"))
    val () = check "negative inside a list" (evalsTo ("(list -1 (- 2) '(3 . -4))", "(-1 -2 (3 . -4))"))
    val () = check "+5 evaluates" (evalsTo ("(+ +5 1)", "6"))
    val () = check "-0 is 0" (prints "-0" = "0")
    val () = check "signs alone or doubled are symbols"
                   (prints "(+ - ~ +- -+5 ~-5 +5x)" = "(+ - ~ +- -+5 ~-5 +5x)")
    val () = check "a symbol keeps its ~" (prints "a~b" = "a~b")

    (* eq? on pairs and procedures *)
    val () = check "eq? of a pair with itself"
                   (evalsTo ("(let ((x (list 1))) (eq? x x))", "#t"))
    val () = check "eq? through car"
                   (evalsTo ("(let ((x (list 1))) (eq? x (car (list x 2))))", "#t"))
    val () = check "eq? of a quoted constant with itself"
                   (evalsTo ("(define x '(1 2)) (eq? x x)", "#t"))
    val () = check "eq? of equal but separate pairs"
                   (evalsTo ("(eq? (list 1) (list 1))", "#f"))
    val () = check "eq? of a pair and its cdr"
                   (evalsTo ("(let ((x (list 1 1))) (eq? x (cdr x)))", "#f"))
    val () = check "eq? of a primitive with itself" (evalsTo ("(eq? car car)", "#t"))
    val () = check "eq? of two primitives" (evalsTo ("(eq? car cdr)", "#f"))
    val () = check "eq? of a closure with itself"
                   (evalsTo ("(let ((p (lambda (x) (+ x 1)))) (eq? p p))", "#t"))
    val () = check "eq? of different closures"
                   (evalsTo ("(eq? (lambda (x) 1) (lambda (x) 2))", "#f"))
    val () = check "eq? of one lambda closed over different variables"
                   (evalsTo ("(define (adder n) (lambda (x) (+ x n))) (eq? (adder 1) (adder 2))",
                             "#f"))
    val () = check "eq? of a pair and a procedure" (evalsTo ("(eq? (list 1) car)", "#f"))

    (* local variables hide special forms *)
    val () = check "parameter named and"
                   (evalsTo ("(define (f and a b) (and a b)) (f + 1 2)", "3"))
    val () = check "let-bound if"
                   (evalsTo ("(let ((if list)) (if 1 2 3))", "(1 2 3)"))
    val () = check "closure sees the hidden keyword"
                   (evalsTo ("(((lambda (or) (lambda (x) (or x))) -) 4)", "-4"))
    val () = check "the keyword is back outside the binding"
                   (evalsTo ("(let ((if list)) 0) (if #t 1 2)", "1"))
    val () = check "global define of a keyword"
                   (evalsTo ("(define begin list) (begin 1 2)", "(1 2)"))
    val () = check "else hidden by a variable"
                   (evalsTo ("(let ((else #f)) (cond (else 1) (#t 2)))", "2"))
    val () = check "malformed special forms error"
                   (List.all lispError ["(quote)", "(if)", "(if 1)", "(if #f 1 2 3)", "(lambda)",
                                        "(define)", "(define x)", "(let)", "(let ((x)) 1)",
                                        "(letrec ((1 2)) 1)", "(and . 1)"])
  in
    Harness.run ()
  end
end
