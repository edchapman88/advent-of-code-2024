open Lib

let cache = Hashtbl.create 1000

let evolve secret =
  match Hashtbl.find_opt cache secret with
  | Some evolved -> evolved
  | None ->
      let one = secret * 64 lxor secret mod 16777216 in
      let two = one / 32 lxor one mod 16777216 in
      let evolved = two * 2048 lxor two mod 16777216 in
      Hashtbl.add cache secret evolved;
      evolved

let evolve_n ~n secret =
  let rec aux ~n secrets cur =
    let secrets' = cur :: secrets in
    if n = 0 then List.rev secrets' else aux ~n:(n - 1) secrets' (evolve cur)
  in
  aux ~n [] secret

let price secret =
  secret |> string_of_int |> String.to_seq |> List.of_seq |> List.rev |> List.hd
  |> Printf.sprintf "%c" |> int_of_string

(* Length of deltas is one less than length of prices. Returns (price, delta) *)
let deltas prices =
  match prices with
  | [] -> failwith "unreachable"
  | _hd :: tl ->
      let drop_last =
        match List.rev prices with
        | [] -> failwith "unreachable"
        | _hd :: tl -> List.rev tl
      in
      List.combine drop_last tl
      |> List.map (fun (price, next_price) -> (next_price, next_price - price))

let sell ~seq (deltas : (int * int) list) =
  let seq = List.to_seq seq in
  let deltas = List.to_seq deltas in
  let rec aux deltas =
    if Seq.length deltas < 4 then None
    else if Seq.take 4 deltas |> Seq.map snd |> Seq.equal Int.equal seq then
      Some (Seq.drop 3 deltas |> Seq.uncons |> Option.get |> fst |> fst)
    else aux (Seq.drop 1 deltas)
  in
  aux deltas

let find_last4 f ls =
  let rec aux last_4 ls =
    match ls with
    | [] -> None
    | hd :: tl ->
        if List.length last_4 < 4 then aux (hd :: last_4) tl
        else if f hd then Some (List.rev last_4)
        else aux (hd :: List.filteri (fun i _ -> i < 3) last_4) tl
  in
  aux [] ls

let parse_inits () =
  Parsing.Text.seq_of_lns "./puzzles/day22.exp"
  |> Seq.map int_of_string |> List.of_seq

let () =
  let inits = parse_inits () in
  inits
  |> List.map (fun init -> evolve_n ~n:2000 init |> List.map price)
  |> List.map deltas
  |> find_last4 (fun (p, _delta) -> p = 9)
(*|> List.map @@ sell ~seq:[ -2; 1; -1; 3 ]*)
(*|> List.fold_left*)
(*(fun acc price ->*)
(*match price with*)
(*| Some p -> acc + p*)
(*  | None -> acc)*)
(*0*)
(*|> Printf.printf "part 2: %i"*)

(*let () =*)
(*let inits = parse_inits () in*)
(*inits*)
(*|> List.map (fun init -> evolve_n ~n:2000 init |> List.rev |> List.hd)*)
(*|> List.fold_left ( + ) 0 |> Printf.printf "part 1: %i"*)
