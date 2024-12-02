open Lib

let monotonic_incr_vec = [ -3; -2; 0; 1; 4; 4; 20 ]
let monotonic_decr_vec = List.rev monotonic_incr_vec
let monotonic_incr a b = b - a >= 0

let%expect_test "pairwise_cond" =
  Sseq.pairwise_cond monotonic_incr @@ List.to_seq monotonic_incr_vec
  |> string_of_bool |> print_endline;

  Sseq.pairwise_cond monotonic_incr @@ List.to_seq monotonic_decr_vec
  |> string_of_bool |> print_endline;
  [%expect {|
      true
      false
      |}]

let%expect_test "print_seq_of_int" =
  Sseq.string_of_int_seq @@ List.to_seq monotonic_incr_vec |> print_endline;
  [%expect {| -3, -2, 0, 1, 4, 4, 20, |}]
