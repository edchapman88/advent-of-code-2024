open Lib

let%expect_test "seq_of_lns" =
  let xs = Parsing.Text.seq_of_lns "./lines_of_text.txt" in
  xs |> Seq.iter @@ print_endline;
  [%expect {|
    first
    second
    third
    |}]

let%expect_test "ws_split" =
  let test_vec = "    first   second  " in
  Parsing.SString.ws_split test_vec |> List.iter (Printf.printf "%s,");
  [%expect {| first,second, |}]
