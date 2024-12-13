open Lib

type equation = {
  x : int;
  y : int;
  ax : int;
  ay : int;
  bx : int;
  by : int;
}

let incr_eq (eq : equation) =
  { eq with x = eq.x + 10000000000000; y = eq.y + 10000000000000 }

let cost (a, b) = (3 * a) + b

(* Is the combination of button presses [a,b] a possible solution to the equation. *)
let buttons_ok equation (a, b) =
  let { x; y; ax; ay; bx; by } = equation in
  x == (a * ax) + (b * bx) && y == (a * ay) + (b * by)

(* From 0 to 100 inclusive. *)
let all_combi =
  let max = 100 in
  let all_vals = Seq.init (max + 1) Fun.id in
  Seq.product all_vals all_vals |> List.of_seq

(* always only 0 or 1 solutions *)
let solution equation = all_combi |> List.find_opt @@ buttons_ok equation

let equation_of_match group_array =
  (* remove full match from group *)
  let group_array = Array.sub group_array 1 (Array.length group_array - 1) in
  match Array.map int_of_string group_array with
  | [| ax; ay; bx; by; x; y |] -> { x; y; ax; ay; bx; by }
  | _ -> failwith "incorrect num of matched groups"

let equations_of_str text =
  let open Re in
  let regex =
    [
      str "Button A: X+";
      group (rep digit);
      str ", Y+";
      group (rep digit);
      str "\nButton B: X+";
      group (rep digit);
      str ", Y+";
      group (rep digit);
      str "\nPrize: X=";
      group (rep digit);
      str ", Y=";
      group (rep digit);
    ]
    |> seq |> compile |> all
  in
  regex text |> List.map @@ fun cnk -> cnk |> Group.all |> equation_of_match

let equations () =
  let text = Core.In_channel.read_all "./puzzles/day13.txt" in
  equations_of_str text

let () =
  equations () |> List.filter_map solution |> List.map cost
  |> List.fold_left ( + ) 0
  |> Printf.printf "part 1: %i\n"

type button =
  | A
  | B

let valid_x_eq_y x =
  if 10000000000000 mod x == 0 then Some (10000000000000 / x) else None

let can_make_x_eq_y equation =
  let { ax; ay; bx; by; _ } = equation in
  let more_x = if ax > bx then A else B in
  let more_y = if ay > by then A else B in
  let rec aux (x, y) a b =
    (*Printf.printf "(%i,%i) %i %i for a=(%i,%i) b=(%i,%i)\n" x y a b ax ay bx by;*)
    if x == y then
      valid_x_eq_y x |> Option.map (fun lambda -> (lambda * a, lambda * b))
    else if x > 100 || y > 100 then None
    else
      let incr = function
        | A -> aux (x + ax, y + ay) (a + 1) b
        | B -> aux (x + bx, y + by) a (b + 1)
      in
      if x > y then incr more_y else incr more_x
  in
  (* start with one press of A *)
  aux (ax, ay) 1 0

let is_pos_int x =
  let diff = Float.abs (x -. Float.round x) in
  (*Printf.printf "diff=%f\n" diff;*)
  diff < 0.001 && x > 0.

let solve ({ x; y; ax; ay; bx; by } : equation) =
  let [ x; y; ax; ay; bx; by ] =
    List.map float_of_int [ x; y; ax; ay; bx; by ]
  in
  let b = (y -. (ay *. x /. ax)) /. (by -. (ay *. bx /. ax)) in
  let a = (x -. (bx *. b)) /. ax in
  Printf.printf "a:%f, b:%f\n" a b;
  if is_pos_int a && is_pos_int b then (
    let a, b = Pair.map (fun x -> x |> Float.round |> int_of_float) (a, b) in
    Printf.printf " int a:%i, int b:%i\n" a b;
    Some (a, b))
  else None

let () =
  equations () |> List.filter_map solve |> List.map cost
  |> List.fold_left ( + ) 0
  |> Printf.printf "part 1: %i\n"

let () =
  equations () |> List.map incr_eq |> List.filter_map solve |> List.map cost
  |> List.fold_left ( + ) 0
  |> Printf.printf "part 2: %i\n"

let () =
  match is_pos_int 50.0000912319 with
  | true -> print_endline "true"
  | false -> print_endline "false"
