open Lib

type button =
  | Numpad of char
  | Dirpad of char

let loc_of_button = function
  | Numpad c -> (
      match c with
      | '7' -> (0, 0)
      | '8' -> (1, 0)
      | '9' -> (2, 0)
      | '4' -> (0, 1)
      | '5' -> (1, 1)
      | '6' -> (2, 1)
      | '1' -> (0, 2)
      | '2' -> (1, 2)
      | '3' -> (2, 2)
      | '0' -> (1, 3)
      | 'A' -> (2, 3)
      | _ -> failwith "unreachable")
  | Dirpad c -> (
      match c with
      | '^' -> (1, 0)
      | 'A' -> (2, 0)
      | '<' -> (0, 1)
      | 'v' -> (1, 1)
      | '>' -> (2, 1)
      | _ -> failwith "unreachable")

let char_of_button = function
  | Dirpad c | Numpad c -> c

let n_of ~n x = List.init n (fun _ -> x)

let print_buttons buttons =
  List.iter (fun b -> Printf.printf "%c," (char_of_button b)) buttons

let print_buttons_ls ls =
  List.iter
    (fun buttons ->
      print_buttons buttons;
      print_endline "")
    ls

let cache = Hashtbl.create 1000

let enter ~from target =
  match Hashtbl.find_opt cache (char_of_button from, char_of_button target) with
  | Some res -> res
  | None ->
      let a, b = (loc_of_button from, loc_of_button target) in
      let dx, dy = Grid.delta a b in

      let after_x = Grid.move_delta ~delta:(dx, 0) a in
      let x_moves =
        if dx > 0 then n_of ~n:(abs dx) '>' else n_of ~n:(abs dx) '<'
      in

      let after_y = Grid.move_delta ~delta:(0, dy) a in
      let y_moves =
        if dy > 0 then n_of ~n:(abs dy) 'v' else n_of ~n:(abs dy) '^'
      in
      let avoiding =
        match from with
        | Numpad _ -> (0, 3)
        | Dirpad _ -> (0, 0)
      in
      let moves =
        if Grid.eq after_x avoiding then [ y_moves @ x_moves ]
        else if Grid.eq after_y avoiding then [ x_moves @ y_moves ]
        else [ x_moves @ y_moves; y_moves @ x_moves ]
      in
      let res =
        moves
        |> List.map (fun moves ->
               moves @ [ 'A' ] |> List.map (fun c -> Dirpad c))
      in
      Hashtbl.add cache (char_of_button from, char_of_button target) res;
      res

let type_in targets =
  let rec aux button_seqs targets cur =
    match targets with
    | [] -> button_seqs
    | target :: other_targets ->
        (* 1 or 2 ways to enter target *)
        let button_seqs' =
          button_seqs
          |> List.fold_left
               (fun new_seqs button_seq ->
                 let ways = enter ~from:cur target in
                 new_seqs @ List.map (fun way -> button_seq @ way) ways)
               []
        in
        aux button_seqs' other_targets target
  in
  let start =
    match List.hd targets with
    | Dirpad _ -> Dirpad 'A'
    | Numpad _ -> Numpad 'A'
  in
  aux [ [] ] targets start

let only_shortest ls =
  if List.length ls = 0 then ls
  else
    let shortest_len =
      List.sort
        (fun l1 l2 -> Stdlib.compare (List.length l1) (List.length l2))
        ls
      |> List.hd |> List.length
    in
    ls |> List.filter (fun ls -> List.length ls = shortest_len)

let rec layered_type ~n_operators targets_seq =
  if n_operators = 1 then List.hd targets_seq
  else
    let targets_seq' =
      targets_seq
      |> List.map (fun targets ->
             print_endline "targets:";
             print_buttons targets;
             (*print_endline "";*)
             let button_seqs' = type_in targets in
             (*print_buttons_ls button_seqs';*)
             only_shortest button_seqs'
             (*|> fun s -> [ List.hd s ]*))
      |> List.concat
    in

    layered_type ~n_operators:(n_operators - 1) targets_seq'

let codes =
  (*[ "029A"; "980A"; "179A"; "456A"; "379A" ]*)
  (*[ "129A"; "176A"; "985A"; "170A"; "528A" ]*)
  (*[ "029A" ]*)
  [ "029" ]
  (*[ "179A"; "456A" ]*)
  (*[ "379A" ]*)
  |> List.map (fun code ->
         String.to_seq code |> Seq.map (fun c -> Numpad c) |> List.of_seq)

let complexity (code, buttons) =
  let num =
    match List.rev code with
    | [] -> failwith "unreachable"
    | _tl :: num ->
        List.rev num |> List.map char_of_button |> List.to_seq |> String.of_seq
        |> int_of_string
  in
  Printf.printf "%i," (List.length buttons);
  (*List.iter (fun b -> Printf.printf "%c" (char_of_button b)) buttons;*)
  num * List.length buttons

let () =
  codes
  |> List.map (fun code -> (code, layered_type ~n_operators:4 [ code ]))
  |> List.map complexity |> List.fold_left ( + ) 0
  |> Printf.printf "\npart 1: %i\n"
