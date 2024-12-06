open Lib

type pos = int * int

type dir =
  | Up
  | Down
  | Left
  | Right

type grid = {
  pos : pos;
  dir : dir;
  invalid : pos list;
  size : int * int;
}

let pos_eq a b =
  let xa, ya = a in
  let xb, yb = b in
  xa == xb && ya == yb

let pos_dir_eq a b =
  let posa, dira = a in
  let posb, dirb = b in
  pos_eq posa posb && dira == dirb

let rot_clk_90 dir =
  match dir with
  | Up -> Right
  | Right -> Down
  | Down -> Left
  | Left -> Up

let move dir pos =
  let x, y = pos in
  match dir with
  | Up -> (x, y + 1)
  | Down -> (x, y - 1)
  | Right -> (x + 1, y)
  | Left -> (x - 1, y)

let contains ls el = List.exists (fun one_of -> pos_eq one_of el) ls
let valid_pos invalid pos = Bool.not (contains invalid pos)
let contains_pos_dir ls el = List.exists (fun one_of -> pos_dir_eq one_of el) ls

(* Return ((last_grid_pos,last_dir), new_grid) *)
let rec step invalid grid =
  let pos' = move grid.dir grid.pos in
  match valid_pos invalid pos' with
  | true -> ((grid.pos, grid.dir), { grid with pos = pos' })
  | false ->
      let dir' = rot_clk_90 grid.dir in
      step invalid { grid with dir = dir' }

let off_grid grid =
  let x, y = grid.pos in
  let maxx, maxy = Pair.map (fun el -> el - 1) grid.size in
  x > maxx || y > maxy || x < 0 || y < 0

let () =
  match off_grid { pos = (-1, 2); size = (3, 3); invalid = []; dir = Up } with
  | true -> print_endline "true"
  | false -> print_endline "false"

type finite =
  | Loop
  | Finite of pos list

(** Returns (visited position,dir) including duplicates. *)
let rec run invalid acc grid =
  let visited, grid' = step invalid grid in
  if contains_pos_dir acc visited then Loop
  else
    let acc' = visited :: acc in
    match off_grid grid' with
    | true -> Finite (List.map fst acc')
    | false -> run invalid acc' grid'

module IntPairs = struct
  type t = int * int

  let compare (x0, y0) (x1, y1) =
    match Stdlib.compare x0 x1 with
    | 0 -> Stdlib.compare y0 y1
    | c -> c
end

module PairsSet = Set.Make (IntPairs)

let depduped visisted = PairsSet.of_list visisted |> PairsSet.to_list

let all_positions char lss =
  (* assuming first row is top row *)
  let lss = List.rev lss in
  (* map over rows *)
  List.mapi
    (fun j row ->
      (* map over row *)
      List.mapi (fun i el -> if el == char then Some (i, j) else None) row
      |> List.filter_map Fun.id)
    lss
  |> List.concat

let grid_size chars =
  let row1 = List.hd chars in
  let n_rows = List.length chars in
  let n_cols = List.length row1 in
  (n_cols, n_rows)

let parse () =
  let lns = Parsing.Text.seq_of_lns "./puzzles/day6.txt" in
  let chars =
    List.of_seq lns |> List.map @@ fun ln -> String.to_seq ln |> List.of_seq
  in
  let invalid = chars |> all_positions '#' in
  (*List.iter (Pair.print_pair print_int) invalid*)
  let start = chars |> all_positions '^' |> List.hd in
  (chars, invalid, start)

let () =
  let chars, invalid, start = parse () in
  match
    run invalid [] { pos = start; size = grid_size chars; dir = Up; invalid }
  with
  | Loop -> failwith "part 1 shouldnt loop"
  | Finite visited ->
      visited |> depduped |> List.length |> Printf.printf "part 1: %i"

let compl_pos_ls pos_ls grid_size =
  (* 3,3 *)
  let maxx, maxy = grid_size in
  let xs = List.init maxx Fun.id |> List.to_seq in
  let ys = List.init maxx Fun.id |> List.to_seq in
  let all = Seq.product xs ys |> List.of_seq in
  List.filter (fun el -> Bool.not (contains pos_ls el)) all

let barrier_options start_pos grid_size invalid =
  let invalid = start_pos :: invalid in
  compl_pos_ls invalid grid_size

let good_barr bar_pos invalid grid =
  let invalid = bar_pos :: invalid in
  match run invalid [] grid with
  | Loop -> true
  | Finite _ -> false

let () =
  let chars, invalid, start = parse () in
  let grid = { pos = start; size = grid_size chars; dir = Up; invalid } in
  let barr_opts = barrier_options start (grid_size chars) invalid in
  barr_opts
  |> List.map (fun opt -> good_barr opt invalid grid)
  |> List.filter Fun.id |> List.length
  |> Printf.printf "\npart 2: %i"
