# leftist-heap-cli (`heap`)

A **leftist heap** — a *persistent* (immutable) min-priority queue — on the
command line, in **OCaml**, in the style of Okasaki's *Purely Functional Data
Structures*. Every operation is built on a single one, `merge`; the heap is
immutable, so older versions stay valid and unchanged. No dependencies — plain
`ocamlopt`.

```
$ echo "42 17 99 3 58 1 76" | heap sort
sorted (7): 1 3 17 42 58 76 99
original heap unchanged: size=7, min=1 (persistent — pops built new heaps)

$ echo "42 17 99 3 58 1 76" | heap top 3
top 3: 1 3 17          # k smallest, via k delete_mins on fresh heaps

$ echo "42 17 99 3 58 1 76" | heap stats
count 7
min   1
```

The array of integers comes from stdin; the operation is an argument
(`sort` | `top K` | `min` | `stats`).

## Run

Needs only the OCaml native compiler (`brew install ocaml`; no opam/dune):

```sh
make test    # build and run the test suite
make         # build ./heap
echo "5 3 8 1 9 2 7" | ./heap sort
```

## Why a functional lens

The recent CLIs were imperative (Rust, Go, Zig). A leftist heap in OCaml shows a
different paradigm: **immutability and structural sharing**. It's a genuine data
structure, not a toy — a mergeable priority queue — expressed the functional way.

## Everything is `merge`

There is no sift-up or sift-down. `insert` merges a singleton; `delete_min`
merges the deposed root's two children. So the whole structure rests on one
recursive function:

```ocaml
let rec merge h1 h2 =
  match h1, h2 with
  | Leaf, h | h, Leaf -> h
  | Node (_, x, a1, b1), Node (_, y, a2, b2) ->
    if x <= y then make_t x a1 (merge b1 h2)
    else make_t y a2 (merge h1 b2)

let insert x h = merge (Node (1, x, Leaf, Leaf)) h
let delete_min = function
  | Leaf -> None
  | Node (_, x, a, b) -> Some (x, merge a b)
```

## Why it's fast: the leftist invariant

`merge` only ever recurses down the two heaps' **right spines**. A leftist heap
keeps every node's right spine at least as short as its left, so those spines are
`O(log n)` long — and so is `merge`, and thus `insert` and `delete_min`. The
invariant is enforced by `make_t`, which puts the higher-ranked child on the left
and stores the rank (the right-spine length) in the node:

```ocaml
let make_t x a b =
  if rank a >= rank b then Node (rank b + 1, x, a, b)
  else Node (rank a + 1, x, b, a)
```

A test checks the invariant structurally over 300 random heaps
(`rank left >= rank right` and `rank = rank right + 1` at every node), alongside
min-heap ordering and that draining the heap yields a sorted list.

## Persistence, for free

Because nodes are never mutated, `insert`/`delete_min` return a *new* heap while
the old one stays intact, sharing most of its structure. `heap sort` drains a
copy and then reports that the original is untouched — you hold "before" and
"after" at once:

```ocaml
(* the same heap value `h` still answers correctly after we drained a copy *)
check "persistence: original min unchanged" (find_min h = Some 0);
check "persistence: original still sorts fully" (to_sorted_list h = sorted xs);
```

```
leftist.ml — the heap: merge, insert, delete_min, find_min, of_list, to_sorted_list
main.ml    — CLI: integers on stdin, op (sort/top/min/stats) as an argument
test.ml    — invariants, heapsort, merge, persistence, 300 randomized cases
```

## License

MIT

<!-- sen-publish:links -->
## Links

- 📝 記事: https://qiita.com/sen-ltd/items/8c5c44aa1d7aac22d357
- 📝 dev.to: https://dev.to/sendotltd/building-a-leftist-heap-cli-in-ocaml-its-all-merge-a-persistent-immutable-priority-queue-and-48io
<!-- /sen-publish:links -->
