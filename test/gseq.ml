open! Lib.Sseq.Gseq

let print_int_seq xs =
  print_string "[";
  Seq.iter (fun num -> Printf.printf "%i," num) xs;
  print_string "]\n"

let print_braid braid =
  braid
  |> Seq.iteri @@ fun i strand ->
     Printf.printf "\nStrand %i:\n" i;
     print_int_seq strand

let ints = Seq.ints 0 |> Seq.take 16
let chunked = chunk 4 ints

let%expect_test "chunk sequence" =
  Seq.iter print_int_seq chunked;
  [%expect
    {|
    [0,1,2,3,]
    [4,5,6,7,]
    [8,9,10,11,]
    [12,13,14,15,]
    |}]

let%expect_test "vertical braid" =
  let gseq = of_seq_seq chunked in
  to_braid Vertical gseq |> print_braid

let%expect_test "horizontal braid" =
  let gseq = of_seq_seq chunked in
  to_braid Horizontal gseq |> print_braid

let%expect_test "pos-diag with no-wrap boundary condition" =
  let gseq = of_seq_seq chunked in
  let period, _ = gseq in
  to_braid PosDiag gseq |> no_wrap period PosDiag |> print_braid
