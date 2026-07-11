(* demo.sml - run a handful of small Scheme programs through sml-lisp's
   reader, evaluator, and printer. Deterministic: pure evaluation, no I/O,
   no randomness. *)

structure L = Lisp

val () = print "sml-lisp demo\n"

(* 1. Bignum arithmetic via `run` (read + eval + print the last form). *)
val () = print "arithmetic:\n"
val () = print ("  (+ 1 2 3)               = " ^ L.run "(+ 1 2 3)" ^ "\n")
val () = print ("  (* (+ 1 2) (- 10 4))    = " ^ L.run "(* (+ 1 2) (- 10 4))" ^ "\n")

(* 2. `define` + recursion: factorial of 10. *)
val fact =
    "(define (fact n) (if (= n 0) 1 (* n (fact (- n 1))))) (fact 10)"
val () = print "define + recursion:\n"
val () = print ("  factorial 10            = " ^ L.run fact ^ "\n")

(* 3. A list operation: build and tear down a list with cons/car/cdr. *)
val () = print "list operations:\n"
val () = print ("  (list 1 2 3)            = " ^ L.run "(list 1 2 3)" ^ "\n")
val () = print ("  (car (cdr '(a b c)))    = " ^ L.run "(car (cdr '(a b c)))" ^ "\n")

(* 4. `read`/`print` round-tripping a literal (quote sugar expands on read). *)
val () = print "read/print round trip:\n"
val () = print ("  '(1 2 3)                 -> " ^ L.print (L.read "'(1 2 3)") ^ "\n")
val () = print ("  #t                       -> " ^ L.print (L.read "#t") ^ "\n")

(* 5. Driving `eval` directly against a shared `baseEnv`, evaluating two forms
   in sequence so the second sees the first's `define`. *)
val env = L.baseEnv ()
val v1 = L.eval (L.read "(define pi-ish 3)", env)
val v2 = L.eval (L.read "(* pi-ish pi-ish)", env)
val () = print "direct eval against baseEnv:\n"
val () = print ("  (define pi-ish 3)       = " ^ L.print v1 ^ "\n")
val () = print ("  (* pi-ish pi-ish)       = " ^ L.print v2 ^ "\n")
