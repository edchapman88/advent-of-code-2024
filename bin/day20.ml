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
  Parsing.Text.seq_of_lns "./puzzles/day20.exp"
  |> Seq.map String.to_seq |> Seq.map List.of_seq |> List.of_seq |> Grid.of_lss

let not_visited ~visited loc =
  visited |> List.exists (fun v -> Grid.eq v loc) |> Bool.not

let rec cheats_from ~grid ~max_cheat_len ~saving ~track ~car_i car : LocSet.t =
  let rec aux ~visited ~cheat_ends paths =
    let open Grid in
    let sorted_paths =
      List.sort
        (fun a b -> Stdlib.compare (List.length a) (List.length b))
        paths
    in
    match sorted_paths with
    | [] -> cheat_ends
    | shortest :: other_paths ->
        let cur = List.hd shortest in
        let locs' =
          all_dirs
          |> List.map @@ move cur
          |> List.filter @@ on_grid (size grid)
          |> List.filter @@ not_visited ~visited
        in
        let visited = visited @ locs' in
        let new_paths, cheat_paths =
          locs'
          |> List.partition_map (fun loc ->
                 if at grid loc = '#' then Left (loc :: shortest)
                 else Right (loc :: shortest))
        in
        let cheat_end_locs =
          cheat_paths
          |> List.filter_map (fun path ->
                 let cheat_len = List.length path - 1 in
                 let cheat_end_loc = List.hd path in
                 let cheat_end_track_i =
                   List.find_index
                     (fun track_loc -> eq track_loc cheat_end_loc)
                     track
                   |> Option.get
                 in
                 if
                   cheat_len <= max_cheat_len
                   && cheat_end_track_i - car_i - cheat_len >= saving
                 then Some cheat_end_loc
                 else None)
        in
        aux ~visited
          ~cheat_ends:(cheat_ends @ cheat_end_locs)
          (other_paths @ new_paths)
  in
  aux ~visited:[ car ] ~cheat_ends:[] [ [ car ] ] |> LocSet.of_list

let good_cheats ~grid ~max_cheat_len ~saving track =
  (* get points on track that are far enough from the end to make a big enough saving *)
  let cheat_from = track >@ List.length track - saving in
  cheat_from
  |> List.mapi (fun car_i car ->
         cheats_from ~grid ~max_cheat_len ~saving ~track ~car_i car)
  |> List.fold_left
       (fun acc cheats -> acc + (LocSet.to_list cheats |> List.length))
       0

let () =
  let grid = grid () in
  let track = track grid in
  good_cheats ~grid ~max_cheat_len:20 ~saving:72 track
  |> Printf.printf "part 2: %i\n"
