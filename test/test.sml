(* test.sml - parse/pretty-print round-trip idempotence over a corpus.

   The canonical RED vector set for sml-mlast: for every source fixture, the
   pretty-printer must be a fixed point after the first pass, i.e.
   format (format s) = format s, where format = PpAst.ppProgram o Parser.parse.
   We also assert that the first format already re-parses (stable shape) and a
   few exact golden renderings to pin the layout. *)

structure Tests =
struct
  open Harness

  fun fmt s = Mlast.format s

  (* idempotence: format is a fixed point after one application *)
  fun checkIdem name s =
    (let
       val once = fmt s
       val twice = fmt once
     in
       if once = twice then check name true
       else (print ("    --- pass 1 ---\n" ^ once
                    ^ "\n    --- pass 2 ---\n" ^ twice ^ "\n");
             check name false)
     end)
    handle e => (print ("    EXN: " ^ exnMessage e ^ "\n"); check name false)

  (* exact golden: format s = expected *)
  fun checkGolden name (s, expected) =
    (let val got = fmt s
     in if got = expected then check name true
        else (print ("    expected:\n" ^ expected
                     ^ "\n    got:\n" ^ got ^ "\n"); check name false)
     end)
    handle e => (print ("    EXN: " ^ exnMessage e ^ "\n"); check name false)

  (* golden source positions: span of a node rendered as "l0:c0-l1:c1" *)
  fun checkSpan name (thunk, expected) =
    (checkString name (expected, Pos.spanToString (thunk ())))
    handle e => (print ("    EXN: " ^ exnMessage e ^ "\n"); check name false)

  (* first val binding (pat, rhs) of a single-declaration program *)
  fun valBind s =
    case Ast.decNode (List.hd (Mlast.parse s)) of
        Ast.DVal (_, (p, e) :: _, _) => (p, e)
      | _ => raise Fail "expected a val binding"

  (* the fixture corpus: small but representative .sml snippets *)
  val corpus : (string * string) list =
    [ ("val/int", "val x = 1")
    , ("val/neg", "val x = ~5")
    , ("val/real", "val pi = 3.14159")
    , ("val/word", "val w = 0wxFF")
    , ("val/string", "val s = \"hello\\nworld\\t!\"")
    , ("val/char", "val c = #\"A\"")
    , ("val/tuple", "val t = (1, 2, 3)")
    , ("val/list", "val xs = [1, 2, 3]")
    , ("val/record", "val r = {a = 1, b = 2, c = 3}")
    , ("val/unit", "val u = ()")
    , ("val/selector", "val first = #1 pair")
    , ("val/typed", "val n = (3 : int)")
    , ("arith", "val y = 1 + 2 * 3 - 4")
    , ("arith/cmp", "val b = a < b andalso b <= c orelse d = e")
    , ("cons", "val l = 1 :: 2 :: 3 :: nil")
    , ("append", "val l = xs @ ys @ zs")
    , ("app/curried", "val z = f a b c")
    , ("app/paren", "val z = f (g x) (h y)")
    , ("fn", "val inc = fn x => x + 1")
    , ("if", "val m = if a < b then b else a")
    , ("case", "val r = case xs of [] => 0 | y :: ys => 1 + length ys")
    , ("let", "val z = let val a = 1 val b = 2 in a + b end")
    , ("while", "val go = while cond do step")
    , ("handle", "val z = f x handle Empty => 0 | Subscript => 1")
    , ("raise", "val z = raise Fail \"boom\"")
    , ("seq", "val z = (a; b; c)")
    , ("nested", "val z = case f x of SOME y => (case y of 0 => a | _ => b) | NONE => c")
    , ("fun/simple", "fun double x = x * 2")
    , ("fun/clauses", "fun fact 0 = 1\n  | fact n = n * fact (n - 1)")
    , ("fun/curried", "fun add x y = x + y")
    , ("fun/tuple", "fun max (a, b) = if a < b then b else a")
    , ("fun/mutual",
       "fun even 0 = true\n  | even n = odd (n - 1)\nand odd 0 = false\n  | odd n = even (n - 1)")
    , ("fun/return-ty", "fun id (x : int) : int = x")
    , ("type", "type point = int * int")
    , ("type/param", "type 'a pair = 'a * 'a")
    , ("type/fn", "type 'a printer = 'a -> string")
    , ("type/record", "type person = {name : string, age : int}")
    , ("datatype",
       "datatype color = Red | Green | Blue")
    , ("datatype/param",
       "datatype 'a tree = Leaf | Node of 'a tree * 'a * 'a tree")
    , ("datatype/withtype",
       "datatype t = T of u\nwithtype u = int list")
    , ("exception", "exception Empty")
    , ("exception/of", "exception Bad of string")
    , ("open", "open List String")
    , ("local", "local\n  val secret = 42\nin\n  fun get () = secret\nend")
    , ("infix-decl",
       "val plus = fn (a, b) => a + b\ninfix 6 plus\nval r = 3 plus 4")
    , ("structure",
       "structure Stack =\nstruct\n  type 'a t = 'a list\n  val empty = []\n  fun push x s = x :: s\nend")
    , ("signature",
       "signature ORD =\nsig\n  type t\n  val compare : t * t -> order\nend")
    , ("functor",
       "functor Pair (X : ORD) =\nstruct\n  type t = X.t * X.t\nend")
    , ("sig/where",
       "signature S = ORD where type t = int")
    , ("nested-struct",
       "structure A =\nstruct\n  structure B =\n  struct\n    val x = 1\n  end\nend")
    , ("opaque", "structure S :> ORD = MyOrd")
    , ("pat/as", "fun f (whole as (a, b)) = whole")
    , ("pat/record", "fun f {a = x, b = y} = x + y")
    , ("pat/flexible", "fun f {a = x, ...} = x")
    , ("pat/wild", "fun f _ = 0")
    , ("longid", "val n = List.length (List.map f xs)")
    , ("bigprog",
       String.concatWith "\n"
         [ "datatype 'a option = NONE | SOME of 'a"
         , "fun map f xs ="
         , "  case xs of"
         , "      [] => []"
         , "    | x :: rest => f x :: map f rest"
         , "fun filter p xs ="
         , "  case xs of"
         , "      [] => []"
         , "    | x :: rest => if p x then x :: filter p rest else filter p rest"
         , "val result = map (fn x => x + 1) (filter (fn x => x > 0) input)" ]) ]

  fun runAll () =
    let
      val () = section "parse / pretty-print idempotence (corpus)"
      val () = List.app (fn (nm, s) => checkIdem ("idem: " ^ nm) s) corpus

      val () = section "golden renderings (layout lock)"
      val () = checkGolden "golden val" ("val   x=1", "val x = 1")
      val () = checkGolden "golden arith fully parenthesised"
                 ("val y = 1+2*3", "val y = (1 + (2 * 3))")
      val () = checkGolden "golden tuple" ("val t=(1,2)", "val t = (1, 2)")
      val () = checkGolden "golden if"
                 ("val z = if a then b else c",
                  "val z = if a then b else c")
      val () = checkGolden "golden fn body"
                 ("val f = fn x=>x+1", "val f = fn x => (x + 1)")

      val () = section "source positions (golden spans)"
      (* whole "val x = 1" declaration: 0-based, end-exclusive *)
      val () = checkSpan "decl span (val x = 1)"
                 (fn () => Ast.decSpan (List.hd (Mlast.parse "val x = 1")),
                  "0:0-0:9")
      val () = checkSpan "bound pat span (x)"
                 (fn () => Ast.patSpan (#1 (valBind "val x = 1")), "0:4-0:5")
      val () = checkSpan "rhs literal span (1)"
                 (fn () => Ast.expSpan (#2 (valBind "val x = 1")), "0:8-0:9")
      (* line tracking: second decl is on line 1 (0-based) *)
      val () = checkSpan "decl span on second line"
                 (fn () => Ast.decSpan (List.nth (Mlast.parse "val a = 1\nval b = 22", 1)),
                  "1:0-1:10")
      val () = checkSpan "bound pat span on second line"
                 (fn () => Ast.patSpan
                             (#1 (case Ast.decNode
                                         (List.nth (Mlast.parse "val a = 1\nval b = 22", 1)) of
                                      Ast.DVal (_, b :: _, _) => b
                                    | _ => raise Fail "shape")),
                  "1:4-1:5")
      (* application node spans both function and argument *)
      val () = checkSpan "application span (f x)"
                 (fn () => Ast.expSpan (#2 (valBind "val y = f x")), "0:8-0:11")
      (* identifier span carries across a newline in the rhs *)
      val () = checkSpan "ident span across newline"
                 (fn () => Ast.expSpan (#2 (valBind "val z =\n  g y")), "1:2-1:5")

      val () = section "span-erased AST equality"
      (* differently-laid-out sources differ as trees ... *)
      val () = check "spans distinguish layout"
                 (Mlast.parse "val x = 1" <> Mlast.parse " val x = 1")
      (* ... but compare equal once spans are erased *)
      val () = check "erase-spans equates layouts"
                 (Ast.eraseProgram (Mlast.parse "val x = 1")
                  = Ast.eraseProgram (Mlast.parse "val    x   =   1"))

      val () = section "structural checks"
      (* a second format pass on the big program is stable *)
      val () = check "bigprog parses"
                 ((ignore (fmt (#2 (List.last corpus))); true) handle _ => false)
      (* malformed input is rejected *)
      val () = checkRaises "unbalanced paren raises" (fn () => fmt "val x = (1 + ")
      val () = checkRaises "garbage raises" (fn () => fmt "val = =")
      (* an oversized fixity precedence must not raise: the old code did an
         unchecked Int.fromString, raising Overflow under MLton's 32-bit int
         (Poly/ML accepted it). The precedence is now bounded, defaulting to 0
         beyond the portable 32-bit range, identically on both compilers. *)
      val () = check "huge fixity precedence does not crash"
                 ((ignore (fmt "infix 99999999999 plus\nval r = 3 plus 4"); true)
                    handle _ => false)
    in () end

  fun run () = (reset (); runAll (); Harness.run ())
end
