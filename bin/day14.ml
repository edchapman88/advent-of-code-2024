open! Lib
open Gseq

type robot = {
  loc : int * int;
  vec : int * int;
}

let robot_of_group g =
  let get pos = Re.Group.get g pos |> int_of_string in
  { loc = (get 1, get 2); vec = (get 3, get 4) }

(* Expected: p=82,54 v=14,-84 *)
let parse_robots text =
  let open Re in
  let regex =
    [
      str "p=";
      group (rep digit);
      str ",";
      group (rep digit);
      str " v=";
      group (seq [ opt (str "-"); rep digit ]);
      str ",";
      group (seq [ opt (str "-"); rep digit ]);
    ]
    |> seq |> compile |> all
  in
  regex text |> List.map @@ robot_of_group

let move_robot ~n ~grid { loc; vec } =
  let loc' = Gseq.move_n ~n ~vec ~grid loc in
  { loc = loc'; vec }

type lr =
  | Left
  | Right

type tb =
  | Top
  | Bottom

let quadrant_of ~grid robot =
  let x, y = robot.loc in
  let w, h = grid.size in
  ((if x <= w / 2 then Left else Right), if y <= h / 2 then Top else Bottom)

let score_of_quads (lt, lb, rt, rb) =
  Printf.printf "quads: %i,%i,%i,%i\n" lt lb rt rb;
  lt * lb * rt * rb

let robots () = Core.In_channel.read_all "./puzzles/day14.exp" |> parse_robots

let () =
  let grid = { size = (11, 7); seq = [] } in
  let grid = { size = (3, 3); seq = [] } in
  let loc = (2, 4) in
  let loc = (10, 6) in
  let loc = (0, 0) in
  let vec = (2, -3) in
  let vec = (-1, -1) in
  let n = 1 in
  let x, y = Gseq.move_n ~n ~vec ~grid loc in
  Printf.printf "%i,%i\n" x y

let () =
  let grid = { size = (11, 7); seq = [] } in
  robots ()
  |> List.map @@ move_robot ~n:100 ~grid
  |> List.map (quadrant_of ~grid)
  |> List.fold_left
       (fun (lt, lb, rt, rb) q ->
         match q with
         | Left, Top -> (lt + 1, lb, rt, rb)
         | Left, Bottom -> (lt, lb + 1, rt, rb)
         | Right, Top -> (lt, lb, rt + 1, rb)
         | Right, Bottom -> (lt, lb, rt, rb + 1))
       (0, 0, 0, 0)
  |> score_of_quads
  |> Printf.printf "part 1: %i\n"
