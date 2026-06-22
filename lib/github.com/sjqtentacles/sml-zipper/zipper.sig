(* zipper.sig

   Generic zippers in pure Standard ML: a zipper is a data structure with a
   "focus" plus enough context to move the focus around in O(1) and rebuild the
   whole structure when done. Two zippers are provided.

   `ListZipper` focuses on one element of a list, with the elements to its left
   and right; it supports O(1) movement, in-place edits, and insertion/deletion
   around the focus.

   `TreeZipper` focuses on one node of a rose tree (`Node of 'a * 'a tree list`),
   with breadcrumbs back to the root; it supports `up`/`down`/`left`/`right`
   navigation, `modify` at the focus, and `toTree` to rebuild.

   Everything is persistent and deterministic: operations return new zippers,
   never mutate, and produce identical results under MLton and Poly/ML.
   Movement that cannot proceed (off either end, above the root, below a leaf)
   returns `NONE` rather than raising. *)

signature ZIPPER =
sig
  (* ---- list zipper ---- *)
  structure ListZipper :
  sig
    type 'a zipper

    val fromList    : 'a list -> 'a zipper        (* focuses head; raises Empty on [] *)
    val toList      : 'a zipper -> 'a list         (* full list, order preserved *)

    val focus       : 'a zipper -> 'a
    val setFocus    : 'a -> 'a zipper -> 'a zipper

    val left        : 'a zipper -> 'a zipper option
    val right       : 'a zipper -> 'a zipper option
    val atStart     : 'a zipper -> bool
    val atEnd       : 'a zipper -> bool

    val insertLeft  : 'a -> 'a zipper -> 'a zipper (* insert just left of focus *)
    val insertRight : 'a -> 'a zipper -> 'a zipper (* insert just right of focus *)
    val delete      : 'a zipper -> 'a zipper option(* remove focus; NONE if now empty *)

    val length      : 'a zipper -> int
    val position    : 'a zipper -> int             (* 0-based index of the focus *)
  end

  (* ---- rose-tree zipper ---- *)
  structure TreeZipper :
  sig
    datatype 'a tree = Node of 'a * 'a tree list
    val leaf : 'a -> 'a tree                       (* Node (x, []) *)

    type 'a zipper

    val fromTree : 'a tree -> 'a zipper            (* focus = root *)
    val toTree   : 'a zipper -> 'a tree            (* rebuild from any focus *)

    val focus    : 'a zipper -> 'a                  (* value at focused node *)
    val subtree  : 'a zipper -> 'a tree             (* focused subtree *)
    val modify   : ('a -> 'a) -> 'a zipper -> 'a zipper
    val setFocus : 'a -> 'a zipper -> 'a zipper

    val up    : 'a zipper -> 'a zipper option
    val down  : 'a zipper -> 'a zipper option       (* to first child *)
    val left  : 'a zipper -> 'a zipper option       (* to left sibling *)
    val right : 'a zipper -> 'a zipper option       (* to right sibling *)

    val isTop    : 'a zipper -> bool
    val children : 'a zipper -> 'a tree list         (* children of the focus *)
  end
end
