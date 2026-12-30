(* lisp.sml

   Implementation of the LISP signature: a reader (s-expression parser) and a
   lexically scoped evaluator with proper tail calls.

   Tail calls. `eval` is written as an explicit loop over a mutable pair
   `(expr, env)`: any construct whose result is the value of a sub-expression in
   tail position (`if`, `cond`, `begin`, `and`, `or`, the body of a `lambda`
   application, `let`/`letrec` bodies) updates the loop variables and continues
   rather than calling `eval` recursively. This guarantees constant stack usage
   for tail recursion uniformly on MLton and Poly/ML. *)

structure Lisp :> LISP =
struct
  datatype value =
      Int of IntInf.int
    | Bool of bool
    | Str of string
    | Sym of string
    | Nil
    | Cons of value ref * value ref
    | Closure of string list * value list * env
    | Prim of string * (value list -> value)

  and env = Env of (string * value ref) list ref list

  exception LispError of string

  fun cons (a, d) = Cons (ref a, ref d)

  (* ---------------------------------------------------------------- reader *)

  (* Hand-written recursive-descent reader over a char list with an index.
     (Parsec-style structure, but self-contained so the package has no deps.) *)

  fun isDelim c =
      Char.isSpace c orelse c = #"(" orelse c = #")"
      orelse c = #"\"" orelse c = #";"

  (* skip whitespace and ; line comments; return new index *)
  fun skipWs (s, i) =
      if i >= String.size s then i
      else let val c = String.sub (s, i)
           in if Char.isSpace c then skipWs (s, i + 1)
              else if c = #";"
                   then let fun toEol j =
                              if j >= String.size s then j
                              else if String.sub (s, j) = #"\n" then j + 1
                              else toEol (j + 1)
                        in skipWs (s, toEol (i + 1)) end
              else i
           end

  (* is the token at i a lone "."? *)
  fun isDot (s, i) =
      String.sub (s, i) = #"."
      andalso (i + 1 >= String.size s orelse isDelim (String.sub (s, i + 1)))

  (* parse one datum starting at index i (after caller's skipWs);
     returns (value, nextIndex) *)
  fun parseDatum (s, i) =
      if i >= String.size s then raise LispError "unexpected end of input"
      else
        let val c = String.sub (s, i) in
          if c = #"(" then parseList (s, i + 1, [])
          else if c = #")" then raise LispError "unexpected )"
          else if c = #"'" then
            let val (v, j) = parseDatum (s, skipWs (s, i + 1))
            in (cons (Sym "quote", cons (v, Nil)), j) end
          else if c = #"\"" then parseString (s, i + 1, [])
          else if isDot (s, i) then raise LispError "unexpected ."
          else parseAtom (s, i)
        end

  and parseList (s, i, acc) =
      let val i = skipWs (s, i) in
        if i >= String.size s then raise LispError "unterminated list"
        else if String.sub (s, i) = #")"
        then (List.foldl cons Nil acc, i + 1)
        else if isDot (s, i) andalso not (List.null acc) then
          (* dotted tail: exactly one datum, then the closing paren *)
          let val (tl, j) = parseDatum (s, skipWs (s, i + 1))
              val j = skipWs (s, j)
          in if j < String.size s andalso String.sub (s, j) = #")"
             then (List.foldl cons tl acc, j + 1)
             else raise LispError "expected ) after dotted tail" end
        else let val (v, j) = parseDatum (s, i)
             in parseList (s, j, v :: acc) end
      end

  and parseString (s, i, acc) =
      if i >= String.size s then raise LispError "unterminated string"
      else let val c = String.sub (s, i) in
        if c = #"\"" then (Str (implode (List.rev acc)), i + 1)
        else if c = #"\\" andalso i + 1 < String.size s then
          let val e = String.sub (s, i + 1)
              val ch = case e of #"n" => #"\n" | #"t" => #"\t"
                              | #"\\" => #"\\" | #"\"" => #"\"" | other => other
          in parseString (s, i + 2, ch :: acc) end
        else parseString (s, i + 1, c :: acc)
      end

  and parseAtom (s, i) =
      let fun take j = if j >= String.size s orelse isDelim (String.sub (s, j))
                       then j else take (j + 1)
          val j = take i
          val tok = String.substring (s, i, j - i)
      in (atomOf tok, j) end

  and atomOf tok =
      if tok = "#t" then Bool true
      else if tok = "#f" then Bool false
      else case intOf tok of SOME n => Int n | NONE => Sym tok

  (* An optional sign ('-', '+', or SML's '~') and digits. Total: any other
     token, such as a lone '-', "-a" or "5x", gives NONE and so reads as a
     symbol (the reader's documented fallback for a malformed atom). *)
  and intOf tok =
      let
        val sign = if tok = "" then #" " else String.sub (tok, 0)
        val signed = Char.contains "-+~" sign
        val body = if signed then String.extract (tok, 1, NONE) else tok
        val negate = signed andalso sign <> #"+"
      in
        if body <> "" andalso CharVector.all Char.isDigit body
        then Option.map (fn n => if negate then IntInf.~ n else n)
                        (IntInf.fromString body)
        else NONE
      end

  fun read s =
      let val i = skipWs (s, 0)
          val (v, j) = parseDatum (s, i)
          val k = skipWs (s, j)
      in if k >= String.size s then v
         else raise LispError "trailing input after datum" end

  fun readAll s =
      let fun loop (i, acc) =
              let val i = skipWs (s, i) in
                if i >= String.size s then List.rev acc
                else let val (v, j) = parseDatum (s, i)
                     in loop (j, v :: acc) end
              end
      in loop (0, []) end

  (* ---------------------------------------------------------------- printer *)

  (* the inverse of the escapes parseString accepts *)
  fun escape c =
      case c of #"\"" => "\\\"" | #"\\" => "\\\\"
              | #"\n" => "\\n" | #"\t" => "\\t" | _ => String.str c

  fun print v =
      case v of
          Int n => String.map (fn #"~" => #"-" | c => c) (IntInf.toString n)
        | Bool true => "#t"
        | Bool false => "#f"
        | Str s => "\"" ^ String.translate escape s ^ "\""
        | Sym s => s
        | Nil => "()"
        | Cons _ => "(" ^ printList v ^ ")"
        | Closure _ => "#<closure>"
        | Prim (name, _) => "#<primitive:" ^ name ^ ">"

  and printList v =
      case v of
          Cons (ref h, ref Nil) => print h
        | Cons (ref h, ref (t as Cons _)) => print h ^ " " ^ printList t
        | Cons (ref h, ref t) => print h ^ " . " ^ print t
        | _ => print v

  (* ---------------------------------------------------------------- env *)

  fun lookup (Env [] : env) name = raise LispError ("unbound variable: " ^ name)
    | lookup (Env (frame :: rest)) name =
        (case List.find (fn (k, _) => k = name) (! frame) of
            SOME (_, r) => r
          | NONE => lookup (Env rest) name)

  fun isBound (Env frames : env) name =
      List.exists (fn frame => List.exists (fn (k, _) => k = name) (! frame))
                  frames

  fun define (Env env : env) name v =
      case env of
          [] => raise LispError "no environment frame"
        | frame :: _ =>
            (case List.find (fn (k, _) => k = name) (! frame) of
                 SOME (_, r) => r := v
               | NONE => frame := (name, ref v) :: (! frame))

  fun pushFrame (Env env : env) binds : env =
      Env (ref (map (fn (k, v) => (k, ref v)) binds) :: env)

  (* ---------------------------------------------------------------- helpers *)

  fun toList Nil = []
    | toList (Cons (ref h, ref t)) = h :: toList t
    | toList _ = raise LispError "improper list where list expected"

  fun isTruthy (Bool false) = false
    | isTruthy _ = true

  fun symName (Sym s) = s
    | symName _ = raise LispError "expected symbol"

  (* ---------------------------------------------------------------- eval *)

  (* the names with their own evaluation rule, unless a variable hides them *)
  fun isKeyword s =
      case s of
          "quote" => true | "if" => true | "cond" => true | "and" => true
        | "or" => true | "begin" => true | "lambda" => true | "define" => true
        | "let" => true | "letrec" => true | _ => false

  (* (name expr) in a let or letrec *)
  fun binding _ (Cons (ref (Sym k), ref (Cons (ref v, ref Nil)))) = (k, v)
    | binding form _ = raise LispError ("malformed " ^ form ^ " binding")

  fun eval (expr, env) =
      let
        (* explicit loop; tail positions update (e, n) and continue *)
        fun loop (e, n : env) =
            case e of
                Int _ => e
              | Bool _ => e
              | Str _ => e
              | Nil => e
              | Closure _ => e
              | Prim _ => e
              | Sym s => ! (lookup n s)
              | Cons (ref (f as Sym s), ref args) =>
                  if isKeyword s andalso not (isBound n s)
                  then special (s, toList args, n)
                  else call (f, args, n)
              | Cons (ref f, ref args) => call (f, args, n)

        and special form =
            case form of
                ("quote", [x], _) => x
              | ("if", c :: th :: els, n) =>
                  if isTruthy (loop (c, n))
                  then loop (th, n)
                  else (case els of [e2] => loop (e2, n)
                                  | [] => Bool false
                                  | _ => raise LispError "malformed if")
              | ("cond", clauses, n) => evalCond (clauses, n)
              | ("and", args, n) => evalAnd (args, n)
              | ("or", args, n) => evalOr (args, n)
              | ("begin", body, n) => loopSeq (body, n)
              | ("lambda", params :: body, n) =>
                  Closure (map symName (toList params), body, n)
              | ("define", [Sym name, rhs], n) =>
                  (define n name (loop (rhs, n)); Sym name)
              | ("define", Cons (ref (Sym name), ref params) :: body, n) =>
                  (* (define (f a b) body...) sugar *)
                  (define n name (Closure (map symName (toList params), body, n));
                   Sym name)
              | ("let", binds :: body, n) =>
                  let val bs = map (fn b => let val (k, v) = binding "let" b
                                            in (k, loop (v, n)) end)
                                   (toList binds)
                  in loopSeq (body, pushFrame n bs) end
              | ("letrec", binds :: body, n) =>
                  let val parsed = map (binding "letrec") (toList binds)
                      val n' = pushFrame n (map (fn (k, _) => (k, Bool false)) parsed)
                      val () = app (fn (k, rhs) => define n' k (loop (rhs, n'))) parsed
                  in loopSeq (body, n') end
              | (name, _, _) => raise LispError ("malformed " ^ name)

        and call (f, args, n) =
            let val fv = loop (f, n)
                val argvs = map (fn a => loop (a, n)) (toList args)
            in case fv of
                   Prim (_, g) => g argvs
                 | Closure (params, body, cenv) =>
                     if length params <> length argvs
                     then raise LispError "arity mismatch"
                     else
                       let val n' = pushFrame cenv (ListPair.zip (params, argvs))
                       in (* tail-call the body in the new frame *)
                          case body of
                              [] => raise LispError "empty lambda body"
                            | _ => loopSeq (body, n')
                       end
                 | _ => raise LispError "attempt to call a non-function"
            end

        (* evaluate a sequence, all but last for effect; last in tail position *)
        and loopSeq ([x], n) = loop (x, n)
          | loopSeq (x :: rest, n) = (loop (x, n); loopSeq (rest, n))
          | loopSeq ([], _) = Bool false

        and evalCond ([], _) = Bool false
          | evalCond (clause :: rest, n) =
              (case clause of
                   Cons (ref test, ref body) =>
                     if (case test of Sym "else" => not (isBound n "else")
                                    | _ => false)
                     then loopSeq (toList body, n)
                     else
                       let val v = loop (test, n)
                       in if isTruthy v
                          then (case toList body of [] => v
                                                  | b => loopSeq (b, n))
                          else evalCond (rest, n)
                       end
                 | _ => raise LispError "malformed cond clause")

        and evalAnd ([], _) = Bool true
          | evalAnd ([x], n) = loop (x, n)
          | evalAnd (x :: rest, n) =
              if isTruthy (loop (x, n)) then evalAnd (rest, n) else Bool false

        and evalOr ([], _) = Bool false
          | evalOr ([x], n) = loop (x, n)
          | evalOr (x :: rest, n) =
              let val v = loop (x, n)
              in if isTruthy v then v else evalOr (rest, n) end
      in
        loop (expr, env)
      end

  (* ---------------------------------------------------------------- prims *)

  fun wantInt (Int n) = n
    | wantInt _ = raise LispError "expected integer"

  fun foldInts f init args = List.foldl (fn (v, acc) => f (acc, wantInt v)) init args

  (* left fold over the arguments; `unary` is the one-argument case, if any *)
  fun arith name f unary args =
      case args of
          [] => raise LispError (name ^ ": needs args")
        | [x] => (case unary of
                      SOME g => Int (g (wantInt x))
                    | NONE => raise LispError (name ^ ": needs at least 2 args"))
        | x :: rest => Int (List.foldl (fn (v, acc) => f (acc, wantInt v))
                                       (wantInt x) rest)

  fun divBy name f (a, b) =
      if b = 0 then raise LispError (name ^ ": division by zero") else f (a, b)

  fun cmpChain f args =
      let fun go (a :: (rest as b :: _)) =
                f (wantInt a, wantInt b) andalso go rest
            | go _ = true
      in Bool (go args) end

  fun baseEnv () : env =
      let
        fun p name g = (name, ref (Prim (name, g)))
        val frame =
          [ p "+" (fn args => Int (foldInts (op +) 0 args)),
            p "*" (fn args => Int (foldInts (op * ) 1 args)),
            p "-" (arith "-" (op -) (SOME IntInf.~)),
            p "div" (arith "div" (divBy "div" IntInf.div) NONE),
            p "mod" (fn [a,b] => Int (divBy "mod" IntInf.mod (wantInt a, wantInt b))
                      | _ => raise LispError "mod: 2 args"),
            p "=" (cmpChain (op =)),
            p "<" (cmpChain (op <)),
            p ">" (cmpChain (op >)),
            p "<=" (cmpChain (op <=)),
            p ">=" (cmpChain (op >=)),
            p "cons" (fn [a,b] => cons (a,b) | _ => raise LispError "cons: 2 args"),
            p "car" (fn [Cons (a,_)] => ! a | _ => raise LispError "car: pair"),
            p "cdr" (fn [Cons (_,d)] => ! d | _ => raise LispError "cdr: pair"),
            p "null?" (fn [Nil] => Bool true | [_] => Bool false
                        | _ => raise LispError "null?: 1 arg"),
            p "pair?" (fn [Cons _] => Bool true | [_] => Bool false
                        | _ => raise LispError "pair?: 1 arg"),
            p "list" (fn args => List.foldr cons Nil args),
            p "not" (fn [v] => Bool (not (isTruthy v)) | _ => raise LispError "not: 1 arg"),
            p "eq?" (fn [a,b] => Bool (eqVal (a,b)) | _ => raise LispError "eq?: 2 args") ]
      in Env [ref frame] end

  and eqVal (Int a, Int b) = a = b
    | eqVal (Bool a, Bool b) = a = b
    | eqVal (Str a, Str b) = a = b
    | eqVal (Sym a, Sym b) = a = b
    | eqVal (Nil, Nil) = true
    | eqVal (Cons (a, _), Cons (b, _)) = a = b      (* the same cell *)
    | eqVal (Prim (a, _), Prim (b, _)) = a = b
      (* The same lambda expression closed over the same frames: such closures
         behave alike, and R7RS lets eq? identify those. *)
    | eqVal (Closure (ps, body, Env fs), Closure (ps', body', Env fs')) =
        ps = ps' andalso fs = fs'
        andalso length body = length body'
        andalso ListPair.all eqVal (body, body')
    | eqVal _ = false

  (* ---------------------------------------------------------------- run *)

  fun run src =
      let val prog = readAll src
          val env = baseEnv ()
          fun loop ([], last) = last
            | loop (e :: rest, _) = loop (rest, SOME (eval (e, env)))
      in case loop (prog, NONE) of
             NONE => ""
           | SOME v => print v
      end
end
