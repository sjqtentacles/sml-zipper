(* demo.sml - list zipper and rose-tree zipper walkthrough. Deterministic:
   identical output on every run and under both compilers. *)

structure L = Zipper.ListZipper
structure T = Zipper.TreeZipper

fun intList xs = "[" ^ String.concatWith "," (List.map Int.toString xs) ^ "]"
fun must (SOME z) = z | must NONE = raise Fail "NONE"

val () = print "List zipper over [10,20,30,40,50]:\n"
val z = L.fromList [10,20,30,40,50]
val () = print ("  focus            = " ^ Int.toString (L.focus z) ^ "\n")
val z2 = must (L.right (must (L.right z)))
val () = print ("  after right,right: focus = " ^ Int.toString (L.focus z2)
                ^ " at position " ^ Int.toString (L.position z2) ^ "\n")
val () = print ("  insertLeft 25    = " ^ intList (L.toList (L.insertLeft 25 z2)) ^ "\n")
val () = print ("  setFocus 999     = " ^ intList (L.toList (L.setFocus 999 z2)) ^ "\n")
val () = print ("  delete focus     = " ^ intList (L.toList (must (L.delete z2))) ^ "\n")
val () = print ("  original kept    = " ^ intList (L.toList z2) ^ "\n")

val () = print "\nRose tree zipper:\n"
val sample =
  T.Node (1,
    [ T.Node (2, [T.leaf 5, T.leaf 6]),
      T.leaf 3,
      T.Node (4, [T.leaf 7]) ])
val tz = T.fromTree sample
val () = print ("  root focus       = " ^ Int.toString (T.focus tz) ^ "\n")
val down = must (T.down tz)
val () = print ("  down -> child    = " ^ Int.toString (T.focus down) ^ "\n")
val sib = must (T.right down)
val () = print ("  right -> sibling = " ^ Int.toString (T.focus sib) ^ "\n")
val gchild = must (T.right (must (T.down down)))
val () = print ("  down,right -> 6  = " ^ Int.toString (T.focus gchild) ^ "\n")
val modified = T.modify (fn x => x * 100) gchild
fun preorder (T.Node (v, cs)) = v :: List.concat (List.map preorder cs)
val () = print ("  preorder before  = " ^ intList (preorder sample) ^ "\n")
val () = print ("  modify 6 -> 600; preorder after = "
                ^ intList (preorder (T.toTree modified)) ^ "\n")
