open Lib

type reindeer = {
  loc : Grid.loc;
  facing : Grid.dir;
}

type path = {
  reindeer : reindeer;
  score : int;
  hist : Grid.loc list;
}

type move = {
  dir : Grid.dir;
  cost : int;
}

(* [n_rots Up Down] is the number of 90 degree rotations required to rotate from [Up] to [Down], in this case 2. *)
let n_rots dira dirb =
  let open Grid in
  if dira = dirb then 0
  else
    match dira with
    | Up -> if dirb = Down then 2 else 1
    | Right -> if dirb = Left then 2 else 1
    | Down -> if dirb = Up then 2 else 1
    | Left -> if dirb = Right then 2 else 1

(* [with_cost ~reindeer dir] is the cost of the reindeer stepping 1 step in the direction [dir]. If the reindeer is facing that direction already then [1], otherwise [1] plus the cost of rotating to first face the correct direction. *)
let with_cost ~reindeer dir =
  let { facing; _ } = reindeer in
  let cost = 1 + (n_rots facing dir * 1000) in
  { dir; cost }

let path_delta_of_move ~reindeer { dir; cost } =
  let loc = Grid.move reindeer.loc dir in
  { reindeer = { loc; facing = dir }; score = cost; hist = [ reindeer.loc ] }

let possible_moves ~grid reindeer =
  let open Grid in
  let not_blocked dir = Bool.not (at grid (move reindeer.loc dir) = '#') in
  all_dirs |> List.filter not_blocked |> List.map @@ with_cost ~reindeer

let add_score score path = { path with score = path.score + score }
let add_hist hist path = { path with hist = List.append path.hist hist }

let incr ~grid path =
  let { reindeer; score; hist } = path in
  let path_deltas =
    possible_moves ~grid reindeer |> List.map (path_delta_of_move ~reindeer)
  in
  path_deltas |> List.map (add_score score) |> List.map (add_hist hist)

let score_diff a b = a.score - b.score
let is_end ~grid { reindeer; _ } = Grid.at grid reindeer.loc = 'E'

(* A visit is an instance of being in a specific location **and** facing the same direction. [None] for no previous visit, [Some (prev_visit, visited_minus_match)] when there is a match. *)
let previous_visit ~visited { reindeer = { loc; facing }; _ } =
  let visited_with_idx = visited |> List.mapi (fun i el -> (i, el)) in
  visited_with_idx
  |> List.find_opt
       (fun
         (_i, { reindeer = { loc = visited_loc; facing = visited_facing }; _ })
       -> Grid.eq visited_loc loc && facing = visited_facing)
  |> Option.map (fun (i, prev_visit) ->
         let with_visit_removed =
           List.remove_assoc i visited_with_idx
           |> List.map (fun (_i, visit) -> visit)
         in
         (prev_visit, with_visit_removed))

let prepend l1 l2 = l1 :: [ l2 ] |> List.concat

let print_grid grid =
  Grid.print_grid (fun c -> List.to_seq [ c ] |> String.of_seq) grid

let add_paths ~new_paths paths =
  let old_paths =
    paths
    |> List.filter (fun old ->
           new_paths
           |> List.exists (fun new_path ->
                  new_path.score = old.score
                  && new_path.reindeer.loc = old.reindeer.loc
                  && new_path.reindeer.facing = old.reindeer.facing)
           |> Bool.not)
  in
  prepend new_paths old_paths

let rec shortest_path ~cur_grid ~grid ~visited paths =
  print_grid cur_grid;
  Unix.sleepf 0.025;
  match List.sort score_diff paths with
  | [] -> failwith "unreachable"
  | shortest :: paths ->
      if is_end ~grid shortest then shortest
      else
        let cur_grid = Grid.overwrite cur_grid shortest.reindeer.loc '@' in
        let visited, new_paths =
          incr ~grid shortest
          |> List.fold_left
               (fun (visited, new_paths) new_path ->
                 match previous_visit ~visited new_path with
                 (* include if unvisited *)
                 | None -> (visited, new_path :: new_paths)
                 | Some (prev, visited_minus_prev) ->
                     (* include with augmented hist if visited before by different hist that is equally scoring *)
                     if prev.score = new_path.score then
                       let hist = List.append prev.hist new_path.hist in
                       (visited_minus_prev, { new_path with hist } :: new_paths)
                       (* include, discarding previous visit with longer path *)
                     else if prev.score > new_path.score then
                       (visited_minus_prev, new_path :: new_paths)
                       (* exclude new_path *)
                     else (visited, new_paths))
               (visited, [])
        in
        let visited = prepend new_paths visited in
        add_paths ~new_paths paths |> shortest_path ~visited ~grid ~cur_grid

let start grid =
  Grid.all_locations 'S' grid |> List.hd |> fun loc ->
  { reindeer = { loc; facing = Right }; score = 0; hist = [ loc ] }

let parse_grid () =
  Parsing.Text.seq_of_lns "./puzzles/day16.txt"
  |> List.of_seq
  |> List.map (fun ln -> String.to_seq ln |> List.of_seq)
  |> Grid.of_lss

let () =
  let grid = parse_grid () in
  let { score; _ } =
    shortest_path ~cur_grid:grid ~grid ~visited:[ start grid ] [ start grid ]
  in
  score |> Printf.printf "part 1: %i\n"

module LocSet = Grid.LocSet ()

(* Part 2. *)
let () =
  let grid = parse_grid () in
  let { hist; _ } =
    shortest_path ~cur_grid:grid ~grid ~visited:[ start grid ] [ start grid ]
  in
  let locset = LocSet.of_list hist |> LocSet.to_list in
  (* Write the locations onto the grid and print. *)
  List.fold_left (fun grid loc -> Grid.overwrite grid loc 'O') grid locset
  |> print_grid;
  (* Size of the set, plus one for the end position. *)
  locset |> List.length |> ( + ) 1 |> Printf.printf "part 2: %i\n"
