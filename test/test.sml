(* Tests for sml-zipper: a list zipper and a rose-tree zipper.

   List zipper: pure movement never changes `toList`; edits at the focus are
   reflected exactly. Tree zipper: any sequence of moves then `toTree` rebuilds
   the original tree (navigation is an identity on the structure); `modify` at a
   focus shows up at the right spot after rebuilding. *)

structure Tests =
struct
  open Harness

  structure L = Zipper.ListZipper
  structure T = Zipper.TreeZipper

  (* unwrap an option move, failing the path if it was NONE *)
  fun must (SOME z) = z
    | must NONE = raise Fail "unexpected NONE move"

  (* run a sequence of moves on a tree zipper *)
  fun moves z fs = List.foldl (fn (f, acc) => must (f acc)) z fs

  (* a small rose tree:
        1
       /|\
      2 3 4
     /|   |
    5 6   7
  *)
  val sample =
    T.Node (1,
      [ T.Node (2, [T.leaf 5, T.leaf 6]),
        T.leaf 3,
        T.Node (4, [T.leaf 7]) ])

  fun runAll () =
    let
      (* ------------------- list zipper ------------------- *)
      val () = section "ListZipper: construction"
      val z = L.fromList [10,20,30,40,50]
      val () = checkInt "focus head" (10, L.focus z)
      val () = checkIntList "toList round trip" ([10,20,30,40,50], L.toList z)
      val () = checkInt "length" (5, L.length z)
      val () = checkInt "position 0" (0, L.position z)
      val () = checkBool "atStart" (true, L.atStart z)
      val () = checkBool "not atEnd" (false, L.atEnd z)
      val () = checkRaises "fromList [] raises" (fn () => L.fromList ([] : int list))

      val () = section "ListZipper: movement preserves toList"
      val z1 = must (L.right z)
      val z2 = must (L.right z1)
      val () = checkInt "focus after 2 rights" (30, L.focus z2)
      val () = checkInt "position 2" (2, L.position z2)
      val () = checkIntList "toList unchanged by movement" ([10,20,30,40,50], L.toList z2)
      val () = checkBool "left then back is same focus"
                 (true, L.focus (must (L.right (must (L.left z2)))) = 30)
      val () = checkBool "left at start is NONE" (true, not (Option.isSome (L.left z)))
      val zEnd = must (L.right (must (L.right z2)))
      val () = checkInt "focus 50" (50, L.focus zEnd)
      val () = checkBool "atEnd true" (true, L.atEnd zEnd)
      val () = checkBool "right at end is NONE" (true, not (Option.isSome (L.right zEnd)))

      val () = section "ListZipper: edits at focus"
      val s = L.setFocus 999 z2
      val () = checkInt "setFocus value" (999, L.focus s)
      val () = checkIntList "setFocus reflected" ([10,20,999,40,50], L.toList s)
      val () = checkIntList "original unchanged" ([10,20,30,40,50], L.toList z2)
      val il = L.insertLeft 25 z2
      val () = checkIntList "insertLeft" ([10,20,25,30,40,50], L.toList il)
      val () = checkInt "insertLeft keeps focus" (30, L.focus il)
      val () = checkInt "insertLeft bumps position" (3, L.position il)
      val ir = L.insertRight 35 z2
      val () = checkIntList "insertRight" ([10,20,30,35,40,50], L.toList ir)
      val () = checkInt "insertRight keeps focus" (30, L.focus ir)

      val () = section "ListZipper: delete"
      val d = must (L.delete z2)        (* delete 30, focus moves right to 40 *)
      val () = checkInt "delete focus -> right neighbour" (40, L.focus d)
      val () = checkIntList "delete removed 30" ([10,20,40,50], L.toList d)
      val dEnd = must (L.delete zEnd)   (* delete 50 (last), focus moves left *)
      val () = checkInt "delete last focuses left" (40, L.focus dEnd)
      val () = checkIntList "delete last list" ([10,20,30,40], L.toList dEnd)
      val () = checkBool "delete only element -> NONE"
                 (true, not (Option.isSome (L.delete (L.fromList [7]))))
      val solo = L.fromList [7]
      val () = checkInt "singleton focus" (7, L.focus solo)
      val () = checkBool "singleton atStart & atEnd"
                 (true, L.atStart solo andalso L.atEnd solo)

      (* ------------------- tree zipper ------------------- *)
      val () = section "TreeZipper: construction & focus"
      val tz = T.fromTree sample
      val () = checkInt "root focus" (1, T.focus tz)
      val () = checkBool "isTop at root" (true, T.isTop tz)
      val () = checkInt "root child count" (3, List.length (T.children tz))

      val () = section "TreeZipper: navigation reaches nodes"
      val c0 = must (T.down tz)                 (* node 2 *)
      val () = checkInt "down -> first child" (2, T.focus c0)
      val () = checkBool "not top after down" (false, T.isTop c0)
      val c1 = must (T.right c0)                (* node 3 *)
      val () = checkInt "right sibling" (3, T.focus c1)
      val c2 = must (T.right c1)                (* node 4 *)
      val () = checkInt "right sibling again" (4, T.focus c2)
      val () = checkBool "right past last sibling NONE" (true, not (Option.isSome (T.right c2)))
      val g0 = must (T.down c0)                 (* node 5, child of 2 *)
      val () = checkInt "down two levels" (5, T.focus g0)
      val g1 = must (T.right g0)                (* node 6 *)
      val () = checkInt "grandchild sibling" (6, T.focus g1)
      val deepC = must (T.down c2)              (* node 7, child of 4 *)
      val () = checkInt "down into node 4" (7, T.focus deepC)
      val () = checkBool "down into leaf NONE" (true, not (Option.isSome (T.down g0)))
      val () = checkBool "left at first sibling NONE" (true, not (Option.isSome (T.left c0)))
      val () = checkBool "up from root NONE" (true, not (Option.isSome (T.up tz)))

      val () = section "TreeZipper: navigation is identity on toTree"
      val () = checkBool "toTree from root = sample" (true, T.toTree tz = sample)
      val () = checkBool "down then toTree = sample" (true, T.toTree c0 = sample)
      val () = checkBool "deep path then toTree = sample" (true, T.toTree g1 = sample)
      val roundTrip = moves tz [T.down, T.down, T.right, T.up, T.up]
      val () = checkBool "down/right/up round-trips to root focus" (true, T.focus roundTrip = 1)
      val () = checkBool "round-trip rebuilds sample" (true, T.toTree roundTrip = sample)
      val () = checkBool "up after down equals original zipper focus"
                 (true, T.focus (must (T.up c0)) = 1)

      val () = section "TreeZipper: modify / setFocus reflected in toTree"
      val m1 = T.modify (fn x => x * 100) g1   (* node 6 -> 600 *)
      val expected1 =
        T.Node (1,
          [ T.Node (2, [T.leaf 5, T.leaf 600]),
            T.leaf 3,
            T.Node (4, [T.leaf 7]) ])
      val () = checkBool "modify at grandchild reflected" (true, T.toTree m1 = expected1)
      val () = checkBool "modify focus value" (true, T.focus m1 = 600)
      val () = checkBool "original tree zipper unchanged" (true, T.toTree g1 = sample)
      val m2 = T.setFocus 42 (must (T.right (must (T.down tz))))  (* node 3 -> 42 *)
      val expected2 =
        T.Node (1,
          [ T.Node (2, [T.leaf 5, T.leaf 6]),
            T.leaf 42,
            T.Node (4, [T.leaf 7]) ])
      val () = checkBool "setFocus at node 3 reflected" (true, T.toTree m2 = expected2)
      val () = checkInt "subtree of node 2" (2,
                 case T.subtree c0 of T.Node (v, _) => v)
      val () = checkInt "subtree child count of node 2" (2,
                 case T.subtree c0 of T.Node (_, cs) => List.length cs)
    in
      Harness.run ()
    end

  val run = runAll
end
