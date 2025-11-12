open Lib

(*type computer = string*)

module ComputerSet = Set.Make (String)

(*type connection = StrSet*)

module ConnSet = Set.Make (ComputerSet)

(*type network = ConnSet*)

let starts_with_t computer = String.starts_with ~prefix:"t" computer

let parse_conns () =
  Parsing.Text.seq_of_lns "./puzzles/day23.exp"
  |> Seq.map (fun ln ->
         String.split_on_char '-' ln
         |> List.fold_left
              (fun conn el -> ComputerSet.add el conn)
              ComputerSet.empty)
  |> List.of_seq

let connections computer conns =
  ConnSet.filter
    (fun conn -> ComputerSet.exists (fun c -> c = computer) conn)
    conns

let is_network conn conns =
  (* make sure the conn isn't in conns *)
  let conns = ConnSet.remove conn conns in
  let a, b = ComputerSet.to_list conn |> Pair.head_pair_of_list in
  (* for a computer, there is exactly one other connection with that computer *)
  let a_conns, b_conns = (connections a conns, connections b conns) in
  let condition1 other_connections =
    other_connections |> ConnSet.to_list |> List.length = 1
  in
  if condition1 a_conns = false || condition1 b_conns = false then None
  else if
    (* a's extra connection must be to the same computer as b's extra connection *)
    a_conns != b_conns
  then None
  else
    (* the shared connection c must have only two connections, one to a and one to b *)
    let a_c = ConnSet.to_list a_conns |> List.hd in
    let b_c = ConnSet.to_list b_conns |> List.hd in
    let c = a_c |> ComputerSet.remove a |> ComputerSet.to_list |> List.hd in
    if connections c conns |> ConnSet.to_list |> List.length = 2 then
      let conns_without_network =
        ConnSet.remove a_c conns |> ConnSet.remove b_c
      in
      let network = ConnSet.add b_c a_conns |> ConnSet.add conn in
      Some (network, conns_without_network)
    else None

let all_networks conn_ls =
  let conn_set = ConnSet.of_list conn_ls in
  let rec aux networks conn_set conn_ls =
    match conn_ls with
    | [] -> networks
    | conn :: other_conns -> (
        match is_network conn conn_set with
        | Some (network, conns_without_network) ->
            aux (network :: networks) conns_without_network other_conns
        | None -> aux networks conn_set other_conns)
  in
  aux [] conn_set conn_ls

let () =
  let conns = parse_conns () in
  let networks = all_networks conns in
  networks |> List.length |> Printf.printf "part 1: %i\n"
