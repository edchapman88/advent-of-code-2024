open Lib

(* Slice from (inclusive). *)
let ( @> ) ls start = List.filteri (fun i _ -> i > start) ls

(* Slice up to (not inclusive). *)
let ( >@ ) ls endd = List.filteri (fun i _ -> i < endd) ls

module LocSet = Grid.LocSet ()

let manhat (ax, ay) (bx, by) = abs (ax - bx) + abs (ay - by)

let cheat_radius n car =
  Seq.product
    (Seq.ints 0 |> Seq.take ((2 * n) + 1))
    (Seq.ints 0 |> Seq.take ((2 * n) + 1))
  |> Seq.map Grid.(fun loc -> loc -@ (n, n) +@ car)
  |> Seq.filter (fun loc -> manhat car loc <= n && Bool.not (Grid.eq car loc))
  |> LocSet.of_seq

let track grid =
  let start = Grid.all_locations 'S' grid |> List.hd in
  let endd = Grid.all_locations 'E' grid |> List.hd in
  let is_end loc = Grid.eq loc endd in
  let in_path ~path loc =
    path |> List.exists (fun path_loc -> Grid.eq loc path_loc)
  in
  let rec find path cur =
    match is_end cur with
    | true -> List.rev (cur :: path)
    | false ->
        let next_loc =
          Grid.all_dirs
          |> List.filter_map (fun dir ->
                 let loc' = Grid.move cur dir in

                 if Grid.at grid loc' != '#' && Bool.not (in_path ~path loc')
                 then Some loc'
                 else None)
          |> List.hd
        in
        find (cur :: path) next_loc
  in
  find [] start

let grid () =
  Parsing.Text.seq_of_lns "./puzzles/day20.txt"
  |> Seq.map String.to_seq |> Seq.map List.of_seq |> List.of_seq |> Grid.of_lss

let good_cheats ~max_cheat_len ~saving track =
  let cheat_from = track >@ List.length track - saving in
  cheat_from
  |> List.mapi (fun i car ->
         let target_tarmac = LocSet.of_list (track @> (i + saving)) in
         LocSet.inter (cheat_radius max_cheat_len car) target_tarmac
         |> LocSet.filter (fun cheat_loc ->
                let cheat_len = manhat cheat_loc car in
                let track_i =
                  track
                  |> List.find_index (fun track_loc ->
                         Grid.eq track_loc cheat_loc)
                  |> Option.get
                in
                track_i - i - cheat_len >= saving))
  |> List.fold_left (fun acc cheats -> acc @ LocSet.to_list cheats) []

(* Part 1. *)
let () =
  let track = track (grid ()) in
  good_cheats ~max_cheat_len:2 ~saving:100 track
  |> List.length
  |> Printf.printf "part 1: %i\n"

(* Part 2. *)
let () =
  let track = track (grid ()) in
  good_cheats ~max_cheat_len:20 ~saving:100 track
  |> List.length
  |> Printf.printf "part 2: %i\n"
