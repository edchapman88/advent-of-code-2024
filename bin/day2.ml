open Lib

let safe_incr a b = b - a > 0 && b - a <= 3
let safe_decr a b = b - a < 0 && b - a >= -3

let safe_levels xs =
  let first_pair = Seq.take 2 xs in
  match Sseq.pairwise_all safe_incr first_pair with
  | true -> Sseq.pairwise_all safe_incr xs
  | false -> Sseq.pairwise_all safe_decr xs

(* Only all of the 1-level-dropped sequences must be considered, because if a full sequence [x :: xs] is safe then the sub-sequence [xs] (with the first level dropped) is also safe. *)
let safe_levels_tol xs =
  xs
  |> ( Seq.mapi @@ fun i _ ->
       Seq.append (Seq.take i xs) (Seq.drop (i + 1) xs) |> safe_levels )
  |> Seq.exists @@ Fun.id

let int_of_safe = function
  | true -> 1
  | false -> 0

let levels_of_line ln =
  ln |> Parsing.SString.ws_split |> List.map @@ int_of_string |> List.to_seq

let seq_of_levels () =
  let lns = Parsing.Text.seq_of_lns "./puzzles/day2.txt" in
  Seq.map levels_of_line lns

let print_count seq_of_bool =
  seq_of_bool |> Seq.map @@ int_of_safe |> Seq.fold_left ( + ) 0
  |> Printf.printf "result: %i\n"

(* Part 1. *)
let () = seq_of_levels () |> Seq.map @@ safe_levels |> print_count

(* Part 2. *)
let () = seq_of_levels () |> Seq.map @@ safe_levels_tol |> print_count
