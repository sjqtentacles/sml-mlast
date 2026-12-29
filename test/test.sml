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

  (* exact golden that must also re-parse to the same tree *)
  fun checkStable name (s, expected) =
    (checkGolden name (s, expected);
     check (name ^ " (same tree)")
       ((Ast.eraseProgram (Mlast.parse expected) = Ast.eraseProgram (Mlast.parse s))
        handle _ => false))

  (* rejected with the library's own exception, not one from the Basis *)
  fun checkParseErr name s =
    check name ((ignore (Mlast.parse s); false)
                handle Parser.Parse _ => true | _ => false)
  fun checkLexErr name s =
    check name ((ignore (Lexer.tokenize s); false)
                handle Lexer.Lex _ => true | _ => false)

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
      (* an oversized fixity precedence must not overflow: SML'97 allows one
         decimal digit, so it is a Parse error, identically on MLton (32-bit
         int) and Poly/ML. *)
      val () = checkParseErr "huge fixity precedence is a parse error, not Overflow"
                 "infix 99999999999 plus\nval r = 3 plus 4"

      val () = section "precedence of andalso / orelse / handle"
      val () = checkGolden "andalso binds tighter than orelse"
                 ("val r = a andalso b orelse c", "val r = ((a andalso b) orelse c)")
      val () = checkGolden "orelse then andalso"
                 ("val r = a orelse b andalso c", "val r = (a orelse (b andalso c))")
      val () = checkGolden "andalso chain is left-associative"
                 ("val r = a andalso b andalso c", "val r = ((a andalso b) andalso c)")
      val () = checkGolden "handle covers the whole andalso"
                 ("val r = a andalso b handle X => c", "val r = (a andalso b) handle X => c")
      val () = checkGolden "handle covers the whole orelse"
                 ("val r = a orelse b handle X => c", "val r = (a orelse b) handle X => c")
      val () = checkGolden "keyword operand extends right"
                 ("val r = a andalso if b then c else d orelse e",
                  "val r = (a andalso (if b then c else (d orelse e)))")
      val () = checkGolden "raise operand"
                 ("val r = a orelse raise X", "val r = (a orelse (raise X))")

      val () = section "parentheses the printer must keep"
      val () = checkStable "fn operand"
                 ("val h = f o (fn x => x)", "val h = (f o (fn x => x))")
      val () = checkStable "if operand"
                 ("val x = (if a then 1 else 2) + 3", "val x = ((if a then 1 else 2) + 3)")
      val () = checkStable "case under a type constraint"
                 ("val x = (case a of b => c) : int", "val x = ((case a of b => c) : int)")
      val () = checkStable "handle and while operands"
                 ("val x = (a handle b => c) orelse (while d do e)",
                  "val x = ((a handle b => c) orelse (while d do e))")
      val () = checkStable "as-pattern operand"
                 ("val f = fn (y as z) :: w => y", "val f = fn ((y as z) :: w) => y")
      val () = checkStable "case body of a non-final clause"
                 ("fun f 0 = (case x of A => 1) | f n = 3",
                  "fun f 0 = (case x of A => 1) | f n = 3")
      val () = checkStable "fn and handle bodies of non-final clauses"
                 ("fun f 0 = (fn x => x) | f 1 = (a handle b => c) | f n = fn y => y",
                  "fun f 0 = (fn x => x) | f 1 = (a handle b => c) | f n = fn y => y")

      val () = section "user fixity"
      val () = checkStable "op on a user infix"
                 ("infix 6 plus\nval r = foldl (op plus) 0 xs",
                  "infix 6 plus\nval r = foldl op plus 0 xs")
      val () = checkStable "op on user infix binders"
                 ("infix 6 plus\nfun op plus (a, b) = a\nval f = fn op plus as x => x",
                  "infix 6 plus\nfun op plus (a, b) = a\nval f = fn op plus as x => x")
      val () = checkStable "nonfix removes op"
                 ("nonfix o\nval r = f o g", "nonfix o\nval r = f o g")
      val () = checkStable "specs take no op"
                 ("infix 6 PLUS\nsignature S = sig datatype t = PLUS of int end",
                  "infix 6 PLUS\nsignature S = sig\n  datatype t = PLUS of int\nend")
      val () = checkStable "infix in let ends with the let"
                 ("val a = let infix 9 f in x f y end\nval b = g f x",
                  "val a = let\n  infix 9 f\nin\n  (x f y)\nend\nval b = g f x")
      val () = checkStable "nonfix in let ends with the let"
                 ("val a = let nonfix o in f o g end\nval b = f o g",
                  "val a = let\n  nonfix o\nin\n  f o g\nend\nval b = (f o g)")
      val () = checkStable "infix in struct ends with the struct"
                 ("structure S = struct infix 9 f end\nval b = g f x",
                  "structure S = struct\n  infix 9 f\nend\nval b = g f x")
      val () = checkStable "infix in local: only the second part survives"
                 ("local infix 9 f in infix 8 h end\nval b = g f x h y",
                  "local\n  infix 9 f\nin\n  infix 8 h\nend\nval b = (g f x h y)")
      val () = checkStable "op after local"
                 ("local infix 9 f in infix 8 h end\nval b = k f (op h)",
                  "local\n  infix 9 f\nin\n  infix 8 h\nend\nval b = k f op h")

      val () = section "simultaneous module bindings"
      val () = checkStable "structure ... and"
                 ("structure A = X and B = A", "structure A = X\nand B = A")
      val () = checkStable "signature ... and"
                 ("signature A = X and B = A", "signature A = X\nand B = A")
      val () = checkStable "functor ... and"
                 ("functor F (X : A) = X and G (X : B) = X",
                  "functor F (X : A) = X\nand G (X : B) = X")
      val () = checkStable "structure spec ... and"
                 ("signature S = sig structure A : X and B : Y end",
                  "signature S = sig\n  structure A : X\n  and B : Y\nend")
      val () = checkInt "one declaration" (1, List.length (Mlast.parse "structure A = X and B = A"))

      val () = section "lexer: escapes and numbers"
      fun str s = List.hd (Lexer.tokensOnly ("\"" ^ s ^ "\""))
      val () = check "control escapes" (str "\\^@\\^A\\^_" = Token.STRING "\000\001\031")
      val () = checkLexErr "control escape below @" "\"\\^!\""
      val () = checkLexErr "control escape above _" "\"\\^a\""
      val () = check "decimal escape 255" (str "\\255" = Token.STRING "\255")
      val () = checkLexErr "decimal escape 256" "\"\\256\""
      val () = checkLexErr "decimal escape 999" "\"\\999\""
      val () = checkLexErr "decimal escape with letters" "\"\\1ab\""
      val () = checkLexErr "decimal escape too short" "\"\\12"
      val () = check "\\uxxxx escape" (str "\\u0041\\u00fF" = Token.STRING "A\255"
                  handle Lexer.Lex _ => false)
      val () = checkLexErr "\\uxxxx above 255" "\"\\u0100\""
      val () = checkLexErr "\\uxxxx bad digit" "\"\\u00g1\""
      val () = check "exponent sign is ~, not -"
                 (Lexer.tokensOnly "1e-5"
                  = [Token.INT "1", Token.ID "e", Token.ID "-", Token.INT "5", Token.EOF])
      val () = check "~ exponent" (Lexer.tokensOnly "1e~5" = [Token.REAL "1e~5", Token.EOF])
      val () = checkLexErr "0x without digits" "val x = 0x"
      val () = checkLexErr "0w without digits" "val x = 0w"
      val () = checkLexErr "0wx without digits" "val x = 0wx"
      val () = checkLexErr "negative word" "val x = ~0w1"
      val () = check "negative hex" (Lexer.tokensOnly "~0x1F" = [Token.INT "~0x1F", Token.EOF])

      val () = section "spans of parenthesised phrases"
      val () = checkSpan "application headed by parentheses"
                 (fn () => Ast.expSpan (Parser.parseExp "(a) b"), "0:0-0:5")
      val () = checkSpan "parenthesised expression"
                 (fn () => Ast.expSpan (Parser.parseExp "((a))"), "0:0-0:5")
      val () = checkSpan "parenthesised pattern"
                 (fn () => Ast.patSpan (#1 (valBind "val (x) :: y = z")), "0:4-0:12")

      val () = section "rejected: not SML'97"
      val () = checkParseErr "clause names differ" "fun f 0 = 1 | g n = 2"
      val () = checkParseErr "type spec mixing abstract and defined"
                 "signature S = sig type t and u = int end"
      val () = checkParseErr "fun without arguments" "fun f = 1"
      val () = checkParseErr "trailing comma in record pattern" "val {a, } = r"
      val () = checkParseErr "trailing comma in tyvar sequence" "type ('a,) t = int"
      val () = checkParseErr "real literal in pattern" "val f = fn 1.5 => 0"
      val () = checkParseErr "qualified fun name" "fun A.f x = 1"
      val () = checkParseErr "qualified type name" "type A.t = int"
      val () = checkParseErr "qualified structure name" "structure A.B = C"
      val () = checkParseErr "qualified as-variable" "val A.x as y = 1"
      val () = checkParseErr "fixity 10" "infix 10 f"
      val () = checkGolden "fixity 9" ("infix 9 f", "infix 9 f")
      val () = checkGolden "where type may be qualified"
                 ("signature S = T where type A.t = int", "signature S = T where type A.t = int")
    in () end

  fun run () = (reset (); runAll (); Harness.run ())
end
