(* heap — a leftist heap (persistent min-priority queue) on the command line.

   Reads whitespace-separated integers from stdin and runs one operation:

     heap sort        pop every element smallest-first (a heapsort)
     heap top K       the K smallest elements
     heap min         the minimum
     heap stats       count and minimum

   Because the heap is persistent, `sort` reports at the end that the original
   heap is unchanged after popping everything from a copy — immutability for
   free via structural sharing. *)

open Leftist

let read_ints () =
  let rec go acc =
    match (try Some (Scanf.scanf " %d" (fun x -> x)) with _ -> None) with
    | Some x -> go (x :: acc)
    | None -> List.rev acc
  in
  go []

let string_of_ints xs = String.concat " " (List.map string_of_int xs)

let cmd_sort h =
  let sorted = to_sorted_list h in
  Printf.printf "sorted (%d): %s\n" (List.length sorted) (string_of_ints sorted);
  (* the heap we just drained was a copy; the original is untouched *)
  (match find_min h with
   | Some m ->
     Printf.printf "original heap unchanged: size=%d, min=%d (persistent — pops built new heaps)\n"
       (size h) m
   | None -> ())

let cmd_top k h =
  (* pop k times; each delete_min returns a fresh heap, original untouched *)
  let rec pop k h acc =
    if k <= 0 then List.rev acc
    else match delete_min h with
      | None -> List.rev acc
      | Some (x, h') -> pop (k - 1) h' (x :: acc)
  in
  let top = pop k h [] in
  Printf.printf "top %d: %s\n" k (string_of_ints top)

let cmd_min h =
  match find_min h with
  | Some m -> Printf.printf "%d\n" m
  | None -> prerr_endline "error: heap is empty"; exit 1

let cmd_stats h =
  Printf.printf "count %d\n" (size h);
  (match find_min h with
   | Some m -> Printf.printf "min   %d\n" m
   | None -> Printf.printf "min   -\n")

let () =
  let op = if Array.length Sys.argv >= 2 then Sys.argv.(1) else "sort" in
  let ints = read_ints () in
  let h = of_list ints in
  match op with
  | "sort" -> cmd_sort h
  | "top" ->
    let k =
      if Array.length Sys.argv >= 3 then
        (try int_of_string Sys.argv.(2) with _ -> (prerr_endline "error: K must be an integer"; exit 1))
      else (prerr_endline "error: `top` needs a count K"; exit 1)
    in
    cmd_top k h
  | "min" -> cmd_min h
  | "stats" -> cmd_stats h
  | other -> Printf.eprintf "error: unknown op %S (use sort/top/min/stats)\n" other; exit 1
