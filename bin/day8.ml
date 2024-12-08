open! Lib
open Lib.Grid

let filter_on_grid size = List.filter (Grid.on_grid size)

let antinodes_of_loc_pair grid_size (loca, locb) =
  let d_ab = delta loca locb in
  [ locb +@ d_ab; loca -@ d_ab ] |> filter_on_grid grid_size

let insert_loc ls (k, loc) =
  match List.assoc_opt k ls with
  | None -> (k, [ loc ]) :: ls
  | Some locs -> (k, loc :: locs) :: List.remove_assoc k ls

let parse () =
  let lns = Parsing.Text.seq_of_lns "./puzzles/day8.txt" in
  let chars =
    List.of_seq lns |> List.map @@ fun ln -> String.to_seq ln |> List.of_seq
  in
  let char_locs =
    Grid.foldi (fun acc loc char -> insert_loc acc (char, loc)) [] chars
  in
  let char_locs = List.remove_assoc '.' char_locs in
  let grid_size = Grid.size chars in
  (grid_size, char_locs)

module IntPairs = struct
  type t = int * int

  let compare (x0, y0) (x1, y1) =
    match Stdlib.compare x0 x1 with
    | 0 -> Stdlib.compare y0 y1
    | c -> c
end

module PairsSet = Set.Make (IntPairs)

let antinodes antinode_fn =
  let grid_size, char_locs = parse () in
  let antinodes_of_loc_pair = antinode_fn grid_size in
  (* For each char, find all the pairs of locations. *)
  let char_antinodes =
    char_locs
    |> List.map (fun (char, locs) ->
           let antinodes =
             locs |> Llist.all_pairs
             |> List.map @@ antinodes_of_loc_pair
             |> List.concat
           in
           (char, antinodes))
  in
  let all_antinodes = char_antinodes |> List.map @@ snd |> List.concat in
  all_antinodes |> PairsSet.of_list |> PairsSet.to_list

let () =
  antinodes antinodes_of_loc_pair |> List.length |> Printf.printf "part 1: %i\n"

let reduce_delta (x, y) =
  let gcd = Utils.gcd x y in
  (x / gcd, y / gcd)

let negate_delta (x, y) = (-1 * x, -1 * y)

let antinodes_of_loc_pair_2 grid_size (loca, locb) =
  let d_ab = delta loca locb |> reduce_delta in
  let rec extend acc loc delta =
    match on_grid grid_size loc with
    | true -> extend (loc :: acc) (loc +@ delta) delta
    | false -> acc
  in
  let pos_extends = extend [] loca d_ab in
  let antinodes = extend pos_extends loca (negate_delta d_ab) in
  antinodes |> filter_on_grid grid_size

let () =
  antinodes antinodes_of_loc_pair_2 |> List.length |> Printf.printf "part 2: %i"
