open Lib

let safe_incr a b = b - a > 0 && b - a <= 3
let safe_decr a b = b - a < 0 && b - a >= -3

let safe_seq xs =
  let xs = Seq.memoize xs in
  let first_pair = Seq.take 2 xs in
  match Sseq.pairwise_cond safe_incr first_pair with
  | true -> Sseq.pairwise_cond safe_incr xs
  | false -> Sseq.pairwise_cond safe_decr xs

type dir =
  | Incr
  | Decr

let safe_seq_tol xs =
  let made_change = ref false in
  let dir = ref Incr in
  let entire_xs = Seq.memoize xs in
  let rec aux xs =
    try
      let fst, snd = Seq.take 2 xs |> List.of_seq |> Pair.head_pair_of_list in
      match !dir with
      | Incr -> (
          match safe_incr fst snd with
          | true -> aux @@ Seq.drop 1 xs
          | false ->
              if !made_change then (
                dir := Decr;
                made_change := false;
                aux entire_xs)
              else (
                made_change := true;
                aux @@ Seq.cons fst (Seq.drop 2 xs)))
      | Decr -> (
          match safe_decr fst snd with
          | true -> aux @@ Seq.drop 1 xs
          | false ->
              if !made_change then safe_seq @@ Seq.drop 1 entire_xs
              else (
                made_change := true;
                aux @@ Seq.cons fst (Seq.drop 2 xs)))
    with _ -> true
  in
  aux entire_xs

let int_of_safe = function
  | true -> 1
  | false -> 0

let seq_of_seqs () =
  let lns = Parsing.Text.seq_of_lns "./puzzles/day2.txt" in
  lns
  |> Seq.map @@ Parsing.SString.ws_split
  |> Seq.map @@ List.map @@ int_of_string
  |> Seq.map @@ List.to_seq

let print_count seq_of_bool =
  seq_of_bool |> Seq.map @@ int_of_safe |> Seq.fold_left ( + ) 0
  |> Printf.printf "result: %i\n"

let () = seq_of_seqs () |> Seq.map @@ safe_seq |> print_count
let () = seq_of_seqs () |> Seq.map @@ safe_seq_tol |> print_count
