(* Tests for the leftist heap. Plain OCaml, no test framework: count failures
   and exit non-zero if any. Run via `make test`. *)

open Leftist

let failures = ref 0
let check name cond =
  if not cond then begin
    incr failures;
    Printf.printf "FAIL: %s\n" name
  end

(* The leftist invariant, checked structurally: for every node, rank(left) >=
   rank(right), and the stored rank equals rank(right) + 1. *)
let rec leftist_ok = function
  | Leaf -> true
  | Node (r, _, a, b) ->
    rank a >= rank b
    && r = rank b + 1
    && leftist_ok a
    && leftist_ok b

(* Min-heap ordering: every node's element <= its children's. *)
let rec heap_ok = function
  | Leaf -> true
  | Node (_, x, a, b) ->
    let ge_child = function Leaf -> true | Node (_, y, _, _) -> x <= y in
    ge_child a && ge_child b && heap_ok a && heap_ok b

let sorted xs = List.sort compare xs

let () =
  (* heapsort: to_sorted_list is the input, ascending *)
  let xs = [ 5; 3; 8; 1; 9; 2; 7; 3; 0; 6 ] in
  let h = of_list xs in
  check "size" (size h = List.length xs);
  check "sorted output" (to_sorted_list h = sorted xs);
  check "find_min" (find_min h = Some (List.fold_left min max_int xs));
  check "leftist invariant" (leftist_ok h);
  check "heap ordering" (heap_ok h);

  (* delete_min returns the min and a valid smaller heap *)
  (match delete_min h with
   | Some (m, h2) ->
     check "delete_min value" (m = 0);
     check "delete_min size" (size h2 = size h - 1);
     check "delete_min still leftist" (leftist_ok h2);
     check "delete_min sorted" (to_sorted_list h2 = List.tl (sorted xs))
   | None -> check "delete_min non-empty" false);

  (* PERSISTENCE: deleting from h must not change h *)
  (match delete_min h with
   | Some (_, _h2) ->
     check "persistence: original size unchanged" (size h = List.length xs);
     check "persistence: original min unchanged" (find_min h = Some 0);
     check "persistence: original still sorts fully" (to_sorted_list h = sorted xs)
   | None -> check "persistence setup" false);

  (* merge equals the sorted union of both heaps *)
  let a = of_list [ 4; 1; 7; 2 ] in
  let b = of_list [ 5; 0; 3; 9; 6 ] in
  let m = merge a b in
  check "merge sorted" (to_sorted_list m = sorted [ 4; 1; 7; 2; 5; 0; 3; 9; 6 ]);
  check "merge leftist" (leftist_ok m);
  check "merge persistence a" (to_sorted_list a = sorted [ 4; 1; 7; 2 ]);
  check "merge persistence b" (to_sorted_list b = sorted [ 5; 0; 3; 9; 6 ]);

  (* empty heap *)
  check "empty is_empty" (is_empty empty);
  check "empty find_min" (find_min empty = None);
  check "empty delete_min" (delete_min empty = None);
  check "empty sorted" (to_sorted_list empty = []);

  (* randomized: invariants hold and output is sorted for many random heaps *)
  Random.init 20260703;
  for _ = 1 to 300 do
    let n = Random.int 200 in
    let ys = List.init n (fun _ -> Random.int 1000) in
    let hh = of_list ys in
    check "rand leftist" (leftist_ok hh);
    check "rand heap-order" (heap_ok hh);
    check "rand sorted" (to_sorted_list hh = sorted ys)
  done;

  if !failures = 0 then (Printf.printf "All tests passed.\n"; exit 0)
  else (Printf.printf "%d failure(s).\n" !failures; exit 1)
