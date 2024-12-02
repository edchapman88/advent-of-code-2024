open Lib

let computation pair =
  let fst, snd = pair in
  abs (fst - snd)

let pair_of_lists =
  let lns = Parsing.Text.seq_of_lns "./puzzles/data.txt" in
  lns
  |> Seq.map @@ Parsing.SString.ws_split
  |> Seq.map @@ Pair.head_pair_of_list
  |> Seq.map @@ Pair.map @@ int_of_string
  |> Seq.memoize |> Seq.unzip |> Pair.map @@ List.of_seq

(* Part 1. *)
let () =
  pair_of_lists |> Pair.map @@ List.sort @@ compare |> fun (fst, snd) ->
  List.combine fst snd
  |> List.fold_left (fun acc pair -> acc + (computation @@ pair)) 0
  |> string_of_int |> print_endline

module IntSet = Set.Make (Int)

(* Part 2. *)
let () =
  let fst, snd = pair_of_lists in
  let occuring = IntSet.of_list @@ fst in
  let snd_occuring_in_fst =
    List.filter (fun el -> IntSet.exists (fun s -> s == el) occuring) snd
  in
  List.fold_left (fun acc el -> acc + el) 0 snd_occuring_in_fst
  |> string_of_int |> print_endline
