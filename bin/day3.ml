open! Lib
module Str = Re.Str

let matches_of_r r n_groups text =
  let rec groups group id =
    if id > n_groups then List.rev group
    else
      let g = Str.matched_group id text in
      groups (g :: group) (id + 1)
  in
  let rec aux matches start_idx =
    try
      let _ = Str.search_forward r text start_idx in
      let start_idx' = Str.match_end () in
      let matches' = groups [] 1 :: matches in
      aux matches' start_idx'
    with Not_found -> List.rev matches
  in
  aux [] 0

let max_3_digit x = x <= 999

let sum_of_text text =
  let r = Str.regexp {|mul(\([0-9]+\),\([0-9]+\))|} in
  let n_groups = 2 in
  matches_of_r r n_groups text
  |> List.map @@ List.map int_of_string
  |> List.filter @@ List.for_all max_3_digit
  |> List.map @@ List.fold_left ( * ) 1
  |> List.fold_left ( + ) 0

(* Part 1. *)
let () =
  let text = Core.In_channel.read_all "./puzzles/day3.txt" in
  sum_of_text text |> Printf.printf "part 1: %i\n"

let valid_chunks text =
  let open Re in
  let regex =
    [ str "do()"; non_greedy (group (rep any)); str "don't()" ]
    |> seq |> compile |> all
  in
  regex text |> List.map @@ fun cnk -> Group.get cnk 1

(* Part 2. *)
let () =
  let text = Core.In_channel.read_all "./puzzles/day3.txt" in
  let text = "do()" ^ text ^ "don't()" in
  text |> valid_chunks |> List.map @@ sum_of_text |> List.fold_left ( + ) 0
  |> Printf.printf "part 2: %i"
