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
    val fromListOpt : 'a list -> 'a zipper option  (* NONE on [] *)
    val toList      : 'a zipper -> 'a list         (* full list, order preserved *)

    val focus       : 'a zipper -> 'a
    val setFocus    : 'a -> 'a zipper -> 'a zipper

    val left        : 'a zipper -> 'a zipper option
    val right       : 'a zipper -> 'a zipper option
    val atStart     : 'a zipper -> bool
    val atEnd       : 'a zipper -> bool

    (* Jump to the first/last element, or to a given 0-based index. *)
    val start       : 'a zipper -> 'a zipper
    val toEnd       : 'a zipper -> 'a zipper
    val moveTo      : int -> 'a zipper -> 'a zipper option

    val insertLeft  : 'a -> 'a zipper -> 'a zipper (* insert just left of focus *)
    val insertRight : 'a -> 'a zipper -> 'a zipper (* insert just right of focus *)
    val delete      : 'a zipper -> 'a zipper option(* remove focus; NONE if now empty *)

    (* Whole-structure transforms. map preserves the focus position
       and applies its function in list order. *)
    val map         : ('a -> 'b) -> 'a zipper -> 'b zipper
    val foldl       : ('a * 'b -> 'b) -> 'b -> 'a zipper -> 'b
    val foldr       : ('a * 'b -> 'b) -> 'b -> 'a zipper -> 'b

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
    val downAt : int -> 'a zipper -> 'a zipper option (* to nth child (0-based) *)
    val left  : 'a zipper -> 'a zipper option       (* to left sibling *)
    val right : 'a zipper -> 'a zipper option       (* to right sibling *)

    (* Navigation helpers. leftmost/rightmost move among siblings (a no-op at
       the root since the root has no siblings). root rebuilds and refocuses
       the root, distinct from toTree which discards the zipper. *)
    val leftmost  : 'a zipper -> 'a zipper
    val rightmost : 'a zipper -> 'a zipper
    val root      : 'a zipper -> 'a zipper

    (* Structural edits at the focus.
       insertChild prepends a subtree as the focus's first child.
       insertLeft/insertRight add a sibling next to the focus (NONE at the root,
       which has no siblings). deleteNode removes the focused subtree and moves
       focus to a sibling or the parent (NONE if it was the lone root). *)
    val insertChild : 'a tree -> 'a zipper -> 'a zipper
    val insertLeft  : 'a tree -> 'a zipper -> 'a zipper option
    val insertRight : 'a tree -> 'a zipper -> 'a zipper option
    val deleteNode  : 'a zipper -> 'a zipper option

    (* Whole-tree traversals over the focused subtree, root-then-children. *)
    val preorder  : 'a zipper -> 'a list
    val postorder : 'a zipper -> 'a list
    val fold      : ('a * 'b -> 'b) -> 'b -> 'a zipper -> 'b  (* preorder fold *)

    val isTop    : 'a zipper -> bool
    val children : 'a zipper -> 'a tree list         (* children of the focus *)
  end
end
