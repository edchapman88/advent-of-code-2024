open Lib
open Lib.Sseq.Gseq

let n_matches char_seq =
  let open Re in
  let text = String.of_seq char_seq in
  let xmas = str "XMAS" |> compile |> all in
  let samx = str "SAMX" |> compile |> all in
  (xmas text |> List.length) + (samx text |> List.length)

let () =
  let lns = Parsing.Text.seq_of_lns "./puzzles/day4.txt" in
  let gseq = lns |> Seq.map @@ String.to_seq |> of_seq_seq in
  let period, _ = gseq in
  let to_test =
    [ Horizontal; Vertical; PosDiag; NegDiag ]
    (*[ Horizontal ]*)
    |> (List.map @@ fun axis -> to_braid axis gseq |> no_wrap period axis)
    |> List.to_seq |> Seq.concat
  in
  (*to_test |> Seq.map @@ String.of_seq |> Seq.iter @@ print_endline;*)
  to_test |> Seq.map @@ n_matches |> Seq.fold_left ( + ) 0 |> print_int

let () =
  let lns = Parsing.Text.seq_of_lns "./puzzles/day4.txt" in
  let lns = Seq.memoize lns in
  let gseq = lns |> Seq.map @@ String.to_seq |> of_seq_seq in
  let period, xs = gseq in
  let cross_starts =
    Seq.ints 0
    |> ( Seq.map @@ fun i ->
         Seq.ints 0 |> Seq.drop (period * i) |> Seq.take (period - 2) )
    |> Seq.take (Seq.length lns - 2)
    |> Seq.concat
  in
  let cross_seqs =
    cross_starts
    |> Seq.map @@ fun start_idx ->
       List.map
         (fun x -> x + start_idx)
         [ 0; 2; period + 1; 2 * period; (2 * period) + 2 ]
       |> List.to_seq
  in
  let valid_crosses =
    cross_seqs
    |> Seq.map (fun cross_seq ->
           Seq.mapi
             (fun i char ->
               if Seq.exists (fun x -> x == i) cross_seq then Some char
               else None)
             xs
           |> Seq.filter_map @@ Fun.id |> String.of_seq
           |> fun str ->
           match str with
           | "MSAMS" | "MMASS" | "SSAMM" | "SMASM" -> 1
           | _ -> 0)
  in
  print_endline "part 2:";
  valid_crosses |> Seq.fold_left ( + ) 0 |> print_int
