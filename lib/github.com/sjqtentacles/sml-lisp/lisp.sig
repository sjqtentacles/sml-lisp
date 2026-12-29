(* lisp.sig

   A small, functional Scheme interpreter for Standard ML.

   Values use arbitrary-precision integers (`IntInf.int`). The evaluator is
   lexically scoped, supports first-class closures, and evaluates tail calls in
   constant stack space (so loops written as tail recursion do not overflow).

   `read` parses one datum from a string; `readAll` parses a sequence. `eval`
   evaluates a datum in an environment. `run` reads a whole program (a sequence
   of top-level forms), evaluates them left to right in a fresh global
   environment seeded with the primitives, and returns the printed form of the
   last result. *)

signature LISP =
sig
  datatype value =
      Int of IntInf.int
    | Bool of bool
    | Str of string
    | Sym of string
    | Nil                       (* the empty list '() *)
    | Cons of value ref * value ref  (* a pair; the refs give it an identity *)
    | Closure of string list * value list * env  (* params, body, captured env *)
    | Prim of string * (value list -> value)

  (* Environments are mutually recursive with values (closures capture an env).
     The representation is hidden under opaque ascription. *)
  and env = Env of (string * value ref) list ref list

  exception LispError of string

  (* Parse exactly one datum (ignoring surrounding whitespace/comments).
     Raises LispError on structurally malformed or trailing input (e.g. an
     unterminated list, an unexpected ')' or a misplaced '.'). `(a . b)` reads
     as `Cons (ref a, ref b)`. An integer may have a sign '-' or '+', or SML's
     '~'. A token that merely fails to
     parse as a number (e.g. a lone '-'/'+', "-a", "5x") is read as a symbol,
     not an error; numeric parsing is total and never raises Subscript/Option. *)
  val read : string -> value

  (* Parse a sequence of data (a whole program). *)
  val readAll : string -> value list

  (* Render a value back to its textual s-expression form. Negative integers
     print with '-'. Strings are quoted
     and escaped, so `read` gives them back. *)
  val print : value -> string

  (* A new pair. *)
  val cons : value * value -> value

  (* A fresh global environment with the standard primitives bound. `eq?`
     compares pairs by identity and `Prim` values by name. *)
  val baseEnv : unit -> env

  (* Evaluate a datum in an environment. Tail calls use constant stack. A
     variable named like a special form hides it. *)
  val eval : value * env -> value

  (* Read + evaluate a whole program; return the printed last result
     ("" if the program is empty). *)
  val run : string -> string
end
