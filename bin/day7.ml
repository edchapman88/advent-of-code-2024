open! Lib

let branch all_ops leaf operand = List.map (fun op -> op leaf operand) all_ops

type equation = {
  test : int;
  seq : int list;
}

let int_seq_of_str s =
  s |> Parsing.SString.ws_split |> List.map @@ int_of_string

let equation_of_line ln =
  match String.split_on_char ':' ln with
  | [] -> failwith "unreachable"
  | hd :: tl ->
      (* Assume only one colon. *)
      let seq = List.hd tl in
      { test = int_of_string hd; seq = int_seq_of_str seq }

type solution =
  | Valid
  | Possible of int

let int_of_sol = function
  | Valid -> failwith "missed a valid solution"
  | Possible p -> p

let ints_of_sols sols = List.map int_of_sol sols

let poss_solutions test solutions =
  List.filter_map (fun sol -> if sol <= test then Some sol else None) solutions

let exists_valid test solutions =
  if List.exists (fun sol -> sol == test) solutions then true else false

type validity =
  | True of int
  | False

let print_int_list ls = Sseq.string_of_int_seq (List.to_seq ls) |> print_endline

let equation_ok all_ops eq =
  match eq.seq with
  | [] -> failwith "empty seq"
  | fs :: [] -> failwith "1 element seq"
  | fs :: sn :: rest ->
      let init_results = List.map (fun op -> op fs sn) all_ops in
      let solutions = poss_solutions eq.test init_results in
      let rec valid poss_acc seq =
        match seq with
        | [] -> if exists_valid eq.test poss_acc then True eq.test else False
        | operand :: tl ->
            let results =
              List.map (fun poss -> branch all_ops poss operand) poss_acc
              |> List.concat
            in
            let solutions = poss_solutions eq.test results in
            valid solutions tl
      in
      valid solutions rest

let parse_equations () =
  let lns = Parsing.Text.seq_of_lns "./puzzles/day7.txt" in
  lns |> Seq.map @@ equation_of_line |> List.of_seq

let () =
  let eqs = parse_equations () in
  let ops = [ ( + ); ( * ) ] in
  let equation_ok = equation_ok ops in
  eqs |> List.map @@ equation_ok
  |> List.fold_left
       (fun acc validity ->
         match validity with
         | True t -> acc + t
         | False -> acc)
       0
  |> Printf.printf "part 1: %i"

let ( ^^ ) a b = string_of_int a ^ string_of_int b |> int_of_string

let () =
  let eqs = parse_equations () in
  let ops = [ ( + ); ( * ); ( ^^ ) ] in
  let equation_ok = equation_ok ops in
  eqs |> List.map @@ equation_ok
  |> List.fold_left
       (fun acc validity ->
         match validity with
         | True t -> acc + t
         | False -> acc)
       0
  |> Printf.printf "part 2: %i"
