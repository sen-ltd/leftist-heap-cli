(* A leftist heap: a persistent (immutable) min-priority queue, in the style of
   Okasaki's "Purely Functional Data Structures".

   Two things make it a nice functional structure:

   1. Every operation is built on a single one, [merge]. [insert] merges a
      singleton; [delete_min] merges the two children of the root. There is no
      separate sift-up/sift-down code — just merge.

   2. It is *persistent*. Because nodes are immutable, an [insert] or
      [delete_min] returns a new heap while every older version stays valid and
      unchanged, sharing most of its structure. You can hold "the heap before"
      and "the heap after" at the same time, for free.

   The "leftist" property is what keeps it fast: each node's right spine is kept
   at least as short as its left, so [merge] — which only ever recurses down
   right spines — runs in O(log n). The rank (a.k.a. s-value) stored in each
   node is the length of its right spine, and [make_t] restores the invariant. *)

type t =
  | Leaf
  | Node of int * int * t * t  (* rank, element, left, right *)

let empty : t = Leaf

let is_empty (h : t) : bool = h = Leaf

(* rank = length of the right spine (0 for a leaf). *)
let rank : t -> int = function
  | Leaf -> 0
  | Node (r, _, _, _) -> r

(* Assemble a node, putting the higher-ranked child on the left so the leftist
   invariant rank(left) >= rank(right) holds; the new rank is rank(right) + 1. *)
let make_t (x : int) (a : t) (b : t) : t =
  if rank a >= rank b then Node (rank b + 1, x, a, b)
  else Node (rank a + 1, x, b, a)

(* The one operation everything else is defined in terms of. Walk the two right
   spines, always keeping the smaller root on top; [make_t] restores leftistness
   on the way back up. *)
let rec merge (h1 : t) (h2 : t) : t =
  match h1, h2 with
  | Leaf, h | h, Leaf -> h
  | Node (_, x, a1, b1), Node (_, y, a2, b2) ->
    if x <= y then make_t x a1 (merge b1 h2)
    else make_t y a2 (merge h1 b2)

let insert (x : int) (h : t) : t = merge (Node (1, x, Leaf, Leaf)) h

let find_min : t -> int option = function
  | Leaf -> None
  | Node (_, x, _, _) -> Some x

(* Remove the minimum (the root): merge its two children. Returns the min and
   the new heap, leaving the input heap untouched (persistence). *)
let delete_min : t -> (int * t) option = function
  | Leaf -> None
  | Node (_, x, a, b) -> Some (x, merge a b)

let of_list (xs : int list) : t =
  List.fold_left (fun h x -> insert x h) empty xs

let rec size : t -> int = function
  | Leaf -> 0
  | Node (_, _, a, b) -> 1 + size a + size b

(* Pop elements smallest-first into a list (a heapsort). The input heap is not
   modified. *)
let to_sorted_list (h : t) : int list =
  let rec go h acc =
    match h with
    | Leaf -> List.rev acc
    | Node (_, x, a, b) -> go (merge a b) (x :: acc)
  in
  go h []
