(* zipper.sml - list zipper and rose-tree zipper.

   ListZipper: a focused element with the left context stored reversed (nearest
   neighbour first) so all moves and edits are O(1).

   TreeZipper: a focused subtree plus a breadcrumb stack. Each breadcrumb records
   the parent's value, the left siblings (reversed) and right siblings, and the
   context above, so the tree can be rebuilt by walking back up. *)

structure Zipper :> ZIPPER =
struct

  (* ---------------------------------------------------------------- *)
  structure ListZipper =
  struct
    (* Zip (left-reversed, focus, right): left's head is the focus's left
       neighbour; right's head is its right neighbour. *)
    datatype 'a zipper = Zip of 'a list * 'a * 'a list

    fun fromList [] = raise Empty
      | fromList (x :: xs) = Zip ([], x, xs)

    fun toList (Zip (l, f, r)) = List.revAppend (l, f :: r)

    fun focus (Zip (_, f, _)) = f
    fun setFocus x (Zip (l, _, r)) = Zip (l, x, r)

    fun left (Zip (lh :: lt, f, r)) = SOME (Zip (lt, lh, f :: r))
      | left (Zip ([], _, _)) = NONE

    fun right (Zip (l, f, rh :: rt)) = SOME (Zip (f :: l, rh, rt))
      | right (Zip (_, _, [])) = NONE

    fun atStart (Zip (l, _, _)) = List.null l
    fun atEnd (Zip (_, _, r)) = List.null r

    fun insertLeft x (Zip (l, f, r)) = Zip (x :: l, f, r)
    fun insertRight x (Zip (l, f, r)) = Zip (l, f, x :: r)

    fun delete (Zip (l, _, rh :: rt)) = SOME (Zip (l, rh, rt))
      | delete (Zip (lh :: lt, _, [])) = SOME (Zip (lt, lh, []))
      | delete (Zip ([], _, [])) = NONE

    fun length (Zip (l, _, r)) = List.length l + 1 + List.length r
    fun position (Zip (l, _, _)) = List.length l
  end

  (* ---------------------------------------------------------------- *)
  structure TreeZipper =
  struct
    datatype 'a tree = Node of 'a * 'a tree list
    fun leaf x = Node (x, [])

    (* A breadcrumb: parent value, left siblings (reversed, nearest first),
       the context above, and right siblings (in order). *)
    datatype 'a crumb =
      Crumb of 'a * 'a tree list * 'a crumb option * 'a tree list

    (* zipper: focused subtree + the crumb above (NONE at the root). *)
    type 'a zipper = 'a tree * 'a crumb option

    fun fromTree t = (t, NONE)

    fun focus (Node (v, _), _) = v
    fun subtree (t, _) = t

    fun modify f (Node (v, cs), ctx) = (Node (f v, cs), ctx)
    fun setFocus x (Node (_, cs), ctx) = (Node (x, cs), ctx)

    fun children (Node (_, cs), _) = cs

    fun isTop (_, NONE) = true
      | isTop (_, SOME _) = false

    fun down (Node (v, c :: cs), ctx) =
          SOME (c, SOME (Crumb (v, [], ctx, cs)))
      | down (Node (_, []), _) = NONE

    fun up (_, NONE) = NONE
      | up (t, SOME (Crumb (v, left, ctx, right))) =
          SOME (Node (v, List.revAppend (left, t :: right)), ctx)

    fun left (_, NONE) = NONE
      | left (t, SOME (Crumb (v, lh :: lt, ctx, right))) =
          SOME (lh, SOME (Crumb (v, lt, ctx, t :: right)))
      | left (_, SOME (Crumb (_, [], _, _))) = NONE

    fun right (_, NONE) = NONE
      | right (t, SOME (Crumb (v, left, ctx, rh :: rt))) =
          SOME (rh, SOME (Crumb (v, t :: left, ctx, rt)))
      | right (_, SOME (Crumb (_, _, _, []))) = NONE

    fun toTree z =
      case up z of
          NONE => #1 z
        | SOME z' => toTree z'
  end
end
