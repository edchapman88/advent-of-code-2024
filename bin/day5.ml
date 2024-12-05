open Lib

let cond_of_line ln =
  String.split_on_char '|' ln
  |> List.map int_of_string |> Pair.head_pair_of_list

let _print_cond cond =
  let f, s = cond in
  Printf.printf "%i|%i\n" f s

let print_page_ls page_ls =
  Sseq.string_of_int_seq (List.to_seq page_ls) |> print_endline

let _print_page_lists page_lists = List.iter print_page_ls page_lists

let not cond =
  let f, s = cond in
  (s, f)

let page_ls_of_line ln = String.split_on_char ',' ln |> List.map int_of_string
let ords_with_hd hd tail = tail |> List.map @@ fun ti -> (hd, ti)

let ords_of_page_ls page_ls =
  let rec aux acc ls =
    match ls with
    | [] -> acc
    | hd :: tail ->
        let ords = ords_with_hd hd tail in
        aux (acc @ ords) tail
  in
  aux [] page_ls

let ord_ok err_conds ord =
  let ord_err =
    List.exists (fun (ef, es) -> ef == fst ord && es == snd ord) err_conds
  in
  let ord_ok = Bool.not ord_err in
  (*if ord_ok then print_endline "ord ok" else print_endline "ord err";*)
  ord_ok

let page_ls_ok conds page_ls =
  let ords = ords_of_page_ls page_ls in
  (*List.iter print_cond ords;*)
  let err_conds = List.map not conds in
  (*print_endline "err conds";*)
  (*List.iter print_cond err_conds;*)
  List.for_all (ord_ok err_conds) ords

let page_ls_err conds page_ls = Bool.not (page_ls_ok conds page_ls)

let midl_page_ls page_ls =
  let mid = List.length page_ls / 2 in
  let m = List.nth page_ls mid in
  m

let conds_n_page_lists () =
  let conds =
    Parsing.Text.seq_of_lns "./puzzles/day5_cond.txt"
    |> Seq.map @@ cond_of_line |> List.of_seq
  in
  let page_lists =
    Parsing.Text.seq_of_lns "./puzzles/day5_pages.txt"
    |> Seq.map @@ page_ls_of_line
  in
  (conds, page_lists)

let () =
  let conds, page_lists = conds_n_page_lists () in
  let ok_page_lists = page_lists |> Seq.filter (page_ls_ok conds) in
  ok_page_lists |> Seq.map @@ midl_page_ls |> Seq.fold_left ( + ) 0
  |> Printf.printf "part 1: %i\n"

let prefixers conds item =
  List.filter_map (fun (f, s) -> if s == item then Some f else None) conds

let _suffixers conds item =
  List.filter_map (fun (f, s) -> if f == item then Some s else None) conds

let drop item ls = List.filter (fun l -> l != item) ls
let exists_in ls focus = List.exists (fun item -> item == focus) ls

let reorder_page_ls conds page_ls =
  let prefixers = prefixers conds in
  let rec aux ordered rest =
    match rest with
    | [] -> List.rev ordered
    | focus :: tl -> (
        let prefixers = prefixers focus in
        let occuring_prefixers = List.filter (exists_in tl) prefixers in
        match occuring_prefixers with
        (* ordered will need to be reversed *)
        | [] -> aux (focus :: ordered) tl
        | pre_focus :: _other_prefixers ->
            let tl' = drop pre_focus tl in
            aux ordered (pre_focus :: focus :: tl'))
  in
  aux [] page_ls

let () =
  let conds, page_lists = conds_n_page_lists () in
  let err_page_lists =
    page_lists |> Seq.filter (page_ls_err conds) |> List.of_seq
  in
  err_page_lists
  |> List.map @@ reorder_page_ls conds
  |> List.map @@ midl_page_ls |> List.fold_left ( + ) 0
  |> Printf.printf "\npart 2: %i"
