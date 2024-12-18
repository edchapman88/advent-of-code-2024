open Lib

let parse_locs () =
  let lns = Parsing.Text.seq_of_lns "./puzzles/day18.txt" |> List.of_seq in
  List.map
    (fun ln ->
      String.split_on_char ',' ln
      |> List.map int_of_string |> Pair.head_pair_of_list)
    lns

let empty_grid (x, y) =
  List.init y (fun _ -> List.init x (fun _ -> '.')) |> Grid.of_lss

let write_bytes ~grid bytes =
  bytes |> List.fold_left (fun grid byte -> Grid.overwrite grid byte '#') grid

module LocSet = Grid.LocSet ()

let poss_moves ~grid ~visited loc =
  Grid.all_dirs
  |> List.filter (fun dir ->
         let loc' = Grid.move loc dir in
         let not_blocked () = Bool.not (Grid.at grid loc' = '#') in
         let not_visited = Option.is_none (LocSet.find_opt loc' visited) in
         let on_grid = Grid.on_grid (Grid.size grid) loc' in
         (*Grid.print_loc loc';*)
         (*Printf.printf "on-grid: %s\n" (string_of_bool on_grid);*)
         (*if on_grid then*)
         (*Printf.printf "not-blocked: %s\n" (string_of_bool (not_blocked ()));*)
         (*Printf.printf "not-visited: %s\n\n" (string_of_bool not_visited);*)
         on_grid && not_blocked () && not_visited)

let incr_path ~grid ~visited path =
  let cur = List.hd path in
  poss_moves ~visited ~grid cur
  |> List.map (fun move -> Grid.move cur move :: path)

let is_end ~grid path =
  Grid.eq (List.hd path) (Grid.size grid |> Pair.map (fun el -> el - 1))

let rec search ~grid ~visited paths =
  let sorted =
    List.sort (fun patha pathb -> List.length patha - List.length pathb) paths
  in
  match sorted with
  | [] -> None
  | shortest :: other_paths ->
      if is_end ~grid shortest then Some (shortest, other_paths)
      else
        let new_paths = incr_path ~visited ~grid shortest in
        let visited =
          new_paths
          |> List.fold_left
               (fun visited new_path -> LocSet.add (List.hd new_path) visited)
               visited
        in
        search ~grid ~visited (other_paths @ new_paths)

let first_n n = List.filteri (fun i _ -> i < n)

let () =
  let bytes = parse_locs () in
  let bytes = first_n 1024 bytes in
  let grid = empty_grid (71, 71) in
  let grid = write_bytes ~grid bytes in
  search ~grid ~visited:LocSet.empty [ [ (0, 0) ] ]
  |> Option.get |> fst |> List.length
  |> (fun path_len -> path_len - 1)
  |> Printf.printf "part 1: %i\n"

let rec try_byte ~grid bytes =
  match bytes with
  | [] -> failwith "unreachable!"
  | byte :: other_bytes -> (
      let grid = Grid.overwrite grid byte '.' in
      match search ~grid ~visited:LocSet.empty [ [ (0, 0) ] ] with
      | Some _ -> byte
      | None -> try_byte ~grid other_bytes)

(* Part 2. *)
let () =
  let bytes = parse_locs () in
  let grid = empty_grid (71, 71) in
  let grid = write_bytes ~grid bytes in
  try_byte ~grid (List.rev bytes) |> fun byte ->
  Printf.printf "part 2: %i,%i" (fst byte) (snd byte)
