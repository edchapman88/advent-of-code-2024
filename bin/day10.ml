open! Lib

type pos = int * int

type loc = {
  pos : pos;
  alt : int;
}

type dir =
  | Up
  | Right
  | Down
  | Left

type 'a grid = {
  size : int * int;
  lss : 'a list list;
}
(** First el of list is the top row, and the nth row. 0th row is the final el of the (top-level) list. *)

let move_pos dir (x, y) =
  match dir with
  | Up -> (x, y + 1)
  | Down -> (x, y - 1)
  | Right -> (x + 1, y)
  | Left -> (x - 1, y)

let loc_of grid (x, y) =
  let sizex, sizey = grid.size in
  let _maxx, maxy = (sizex - 1, sizey - 1) in
  let row = List.nth grid.lss (maxy - y) in
  { alt = List.nth row x; pos = (x, y) }

let move grid dir loc =
  let pos' = move_pos dir loc.pos in
  if Grid.on_grid grid.size pos' then
    Some { pos = pos'; alt = (loc_of grid pos').alt }
  else None

let uphill loca locb = locb.alt - loca.alt == 1
let end_trail loc = loc.alt == 9

let rec n_triails grid loc =
  [ Up; Down; Left; Right ]
  |> (List.filter_map @@ fun dir -> move grid dir loc)
  |> List.filter @@ uphill loc
  |> List.fold_left
       (fun acc new_loc ->
         if end_trail new_loc then acc + 1 else acc + n_triails grid new_loc)
       0

let parse_grid () =
  let lns = Parsing.Text.seq_of_lns "./puzzles/day10.exp" in
  let alts =
    List.of_seq lns
    |> List.map @@ fun ln ->
       String.to_seq ln |> List.of_seq
       |> List.map @@ String.make 1
       |> List.map @@ int_of_string
  in
  { size = Grid.size alts; lss = alts }

let () =
  let grid = parse_grid () in
  let zeros = Grid.all_positions 0 grid.lss |> List.map @@ loc_of grid in
  let trailheads =
    zeros |> List.map @@ fun zero_loc -> n_triails grid zero_loc
  in
  trailheads |> List.iter @@ Printf.printf "%i,";
  trailheads |> List.fold_left ( + ) 0 |> Printf.printf "part 1: %i\n"
