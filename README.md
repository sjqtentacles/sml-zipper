# sml-zipper

[![CI](https://github.com/sjqtentacles/sml-zipper/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-zipper/actions/workflows/ci.yml)

Generic **zippers** in pure Standard ML — a data structure with a movable
"focus" and enough context to navigate in O(1) and rebuild the whole structure
when done.

- **`Zipper.ListZipper`** — focuses one element of a list, with the elements to
  its left and right. O(1) `left`/`right`, `setFocus`, `insertLeft`/`insertRight`,
  and `delete` around the focus.
- **`Zipper.TreeZipper`** — focuses one node of a rose tree
  (`Node of 'a * 'a tree list`) with breadcrumbs to the root. `up`/`down`/`left`/
  `right` navigation, `modify` at the focus, and `toTree` to rebuild.

Everything is persistent and deterministic: operations return new zippers, never
mutate, and produce identical results under **MLton** and **Poly/ML**. Movement
that cannot proceed (off either end, above the root, below a leaf) returns
`NONE` rather than raising.

No dependencies, no FFI, no threads, no clock, no randomness.

## API

```sml
structure Zipper : sig
  structure ListZipper : sig
    type 'a zipper
    val fromList    : 'a list -> 'a zipper        (* raises Empty on [] *)
    val fromListOpt : 'a list -> 'a zipper option  (* NONE on [] *)
    val toList      : 'a zipper -> 'a list
    val focus       : 'a zipper -> 'a
    val setFocus    : 'a -> 'a zipper -> 'a zipper
    val left        : 'a zipper -> 'a zipper option
    val right       : 'a zipper -> 'a zipper option
    val atStart     : 'a zipper -> bool
    val atEnd       : 'a zipper -> bool
    val start       : 'a zipper -> 'a zipper        (* jump to first element *)
    val toEnd       : 'a zipper -> 'a zipper         (* jump to last element *)
    val moveTo      : int -> 'a zipper -> 'a zipper option  (* 0-based *)
    val insertLeft  : 'a -> 'a zipper -> 'a zipper
    val insertRight : 'a -> 'a zipper -> 'a zipper
    val delete      : 'a zipper -> 'a zipper option
    val map         : ('a -> 'b) -> 'a zipper -> 'b zipper  (* keeps focus pos *)
    val foldl       : ('a * 'b -> 'b) -> 'b -> 'a zipper -> 'b
    val foldr       : ('a * 'b -> 'b) -> 'b -> 'a zipper -> 'b
    val length      : 'a zipper -> int
    val position    : 'a zipper -> int
  end
  structure TreeZipper : sig
    datatype 'a tree = Node of 'a * 'a tree list
    val leaf : 'a -> 'a tree
    type 'a zipper
    val fromTree : 'a tree -> 'a zipper
    val toTree   : 'a zipper -> 'a tree
    val focus    : 'a zipper -> 'a
    val subtree  : 'a zipper -> 'a tree
    val modify   : ('a -> 'a) -> 'a zipper -> 'a zipper
    val setFocus : 'a -> 'a zipper -> 'a zipper
    val up    : 'a zipper -> 'a zipper option
    val down  : 'a zipper -> 'a zipper option
    val downAt : int -> 'a zipper -> 'a zipper option  (* nth child, 0-based *)
    val left  : 'a zipper -> 'a zipper option
    val right : 'a zipper -> 'a zipper option
    val leftmost  : 'a zipper -> 'a zipper            (* first sibling *)
    val rightmost : 'a zipper -> 'a zipper            (* last sibling *)
    val root      : 'a zipper -> 'a zipper            (* refocus the root *)
    val insertChild : 'a tree -> 'a zipper -> 'a zipper
    val insertLeft  : 'a tree -> 'a zipper -> 'a zipper option
    val insertRight : 'a tree -> 'a zipper -> 'a zipper option
    val deleteNode  : 'a zipper -> 'a zipper option
    val preorder  : 'a zipper -> 'a list
    val postorder : 'a zipper -> 'a list
    val fold      : ('a * 'b -> 'b) -> 'b -> 'a zipper -> 'b  (* preorder *)
    val isTop    : 'a zipper -> bool
    val children : 'a zipper -> 'a tree list
  end
end
```

## Example

```sml
structure L = Zipper.ListZipper
val z = L.fromList [10,20,30,40,50]
val z2 = valOf (L.right (valOf (L.right z)))  (* focus 30 *)
val [10,20,999,40,50] = L.toList (L.setFocus 999 z2)
val SOME z3 = L.delete z2                     (* drops 30, focus -> 40 *)

structure T = Zipper.TreeZipper
val tree = T.Node (1, [T.Node (2, [T.leaf 5, T.leaf 6]), T.leaf 3])
val z  = T.fromTree tree
val n6 = valOf (T.right (valOf (T.down (valOf (T.down z)))))  (* focus 6 *)
val tree' = T.toTree (T.modify (fn x => x * 100) n6)          (* 6 -> 600 *)

(* New helpers *)
val [1,2,5,6,3] = T.preorder z                 (* root-then-children *)
val n3 = valOf (T.downAt 1 z)                  (* jump straight to 2nd child *)
val z' = valOf (T.insertRight (T.leaf 4) n3)   (* add a sibling after node 3 *)
val rootZ = T.root n6                          (* climb back, refocus the root *)

structure L2 = Zipper.ListZipper
val lz = L2.fromList [10,20,30,40,50]
val SOME at3 = L2.moveTo 3 lz                  (* focus 40 *)
val [11,21,31,41,51] = L2.toList (L2.map (fn x => x + 1) lz)
val 150 = L2.foldl (op +) 0 lz

```

Running [`examples/demo.sml`](examples/demo.sml) with `make example` prints:

```
List zipper over [10,20,30,40,50]:
  focus            = 10
  after right,right: focus = 30 at position 2
  insertLeft 25    = [10,20,25,30,40,50]
  setFocus 999     = [10,20,999,40,50]
  delete focus     = [10,20,40,50]
  original kept    = [10,20,30,40,50]

Rose tree zipper:
  root focus       = 1
  down -> child    = 2
  right -> sibling = 3
  down,right -> 6  = 6
  preorder before  = [1,2,5,6,3,4,7]
  modify 6 -> 600; preorder after = [1,2,5,600,3,4,7]
```

## Build & test

Requires [MLton](http://mlton.org/) and/or [Poly/ML](https://polyml.org/).

```sh
make test        # build + run the suite under MLton
make test-poly   # run the suite under Poly/ML
make all-tests   # both
make example     # build + run the demo
make clean
```

## Installing with smlpkg

```sh
smlpkg add github.com/sjqtentacles/sml-zipper
smlpkg sync
```

Reference `lib/github.com/sjqtentacles/sml-zipper/zipper.mlb` from your own
`.mlb` (MLton / MLKit), or feed `sources.mlb` to `tools/polybuild` (Poly/ML).

## Layout

```
sml.pkg                                       smlpkg manifest
Makefile                                      MLton + Poly/ML targets
.github/workflows/ci.yml                      CI: MLton + Poly/ML
lib/github.com/sjqtentacles/sml-zipper/
  zipper.sig     ZIPPER signature
  zipper.sml     ListZipper + TreeZipper implementation
  sources.mlb    ordered source list
  zipper.mlb     public basis
examples/
  demo.sml       list + tree zipper walkthrough
test/
  harness.sml    shared assertion harness
  test.sml       navigation / edit / rebuild vectors (96 checks)
  entry.sml / main.sml
tools/polybuild  Poly/ML build wrapper
```

## Tests

96 deterministic checks. For the list zipper, pure movement never changes
`toList`, jump helpers (`start`/`toEnd`/`moveTo`) land on the right element,
`map` preserves the focus position, `foldl`/`foldr` traverse in list order, and
`setFocus`/`insertLeft`/`insertRight`/`delete` edit exactly the right spot (with
persistence verified). For the tree zipper, every navigation path followed by
`toTree` rebuilds the original tree, `downAt`/`leftmost`/`rightmost`/`root` reach
the expected nodes, structural edits (`insertChild`/`insertLeft`/`insertRight`/
`deleteNode`) produce the expected rebuilt tree and move focus sensibly, boundary
moves return `NONE`, and `preorder`/`postorder`/`fold` visit nodes in the
documented order. Run `make all-tests` to verify identical output under both
compilers.

## License

MIT. See [LICENSE](LICENSE).
