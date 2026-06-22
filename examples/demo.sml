(* demo.sml - deterministic `make example` asset.

   Takes a deliberately messy source string, parses it with sml-mlast and
   re-emits the canonical pretty-printed form, then confirms the round-trip is
   idempotent. Output is byte-identical under MLton and Poly/ML. *)

val messy =
  String.concatWith "\n"
    [ "datatype 'a tree=Leaf|Node of 'a tree*'a*'a tree"
    , "fun size t=case t of Leaf=>0|Node(l,_,r)=>1+size l+size r"
    , "val sample=Node(Node(Leaf,1,Leaf),2,Node(Leaf,3,Leaf))"
    , "val total=size sample" ]

val canonical = Mlast.format messy

val () = print "input (messy):\n"
val () = print messy
val () = print "\n\ncanonical (parse -> pretty-print):\n"
val () = print canonical
val () = print "\n\nidempotent (format (format x) = format x): "
val () = print (if Mlast.idempotent messy then "yes" else "no")
val () = print "\n"
