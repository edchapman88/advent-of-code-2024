(** Assumes a grid where the top row is zero indexed, i.e. the [(x,y)] locations are as follows:
  [[ (0,0); (1,0); (2,0) ];
   [ (0,1); (1,1); (2,1) ];
   [ (0,2); (1,20; (2,2) ]]
  *)

type dir =
  | Up
  | Right
  | Down
  | Left

type loc = int * int

let move (x, y) dir =
  match dir with
  | Up -> (x, y + 1)
  | Down -> (x, y - 1)
  | Right -> (x + 1, y)
  | Left -> (x - 1, y)

type size = int * int
(** A 3x3 grid (9 elements in total) has size [(3,3)]. *)

let off_grid size (x, y) =
  let maxx, maxy = Pair.map (fun el -> el - 1) size in
  x > maxx || y > maxy || x < 0 || y < 0

let on_grid size loc = Bool.not (off_grid size loc)
let ( +@ ) (ax, ay) (bx, by) = (ax + bx, ay + by)
let ( -@ ) (ax, ay) (bx, by) = (ax - bx, ay - by)
let delta (ax, ay) (bx, by) = (bx - ax, by - ay)
let eq (ax, ay) (bx, by) = ax == bx && ay == by

let all_positions focus lss =
  (* assuming first row is top row *)
  let lss = List.rev lss in
  (* map over rows *)
  List.mapi
    (fun j row ->
      (* map over row *)
      List.mapi (fun i el -> if el == focus then Some (i, j) else None) row
      |> List.filter_map Fun.id)
    lss
  |> List.concat

let fold f (acc : 'acc) (lss : 'a list list) =
  List.fold_left (fun acc row -> List.fold_left f acc row) acc lss

let mapi f lss =
  (* assuming first row is top row *)
  List.rev lss
  |> List.mapi (fun row_idx row ->
         row |> List.mapi (fun col_idx el -> f (col_idx, row_idx) el))

let foldi f (acc : 'acc) (lss : 'a list list) =
  (* map to (loc, el) tuple *)
  lss
  |> mapi (fun loc el -> (loc, el))
  |> fold (fun acc (loc, el) -> f acc loc el) acc

let size lss =
  let row1 = List.hd lss in
  let n_rows = List.length lss in
  let n_cols = List.length row1 in
  (n_cols, n_rows)

let at lss (x, y) =
  List.nth lss (List.length lss - y - 1) |> fun row -> List.nth row x

let print_loc (x, y) = Printf.printf "(%i,%i)\n" x y
