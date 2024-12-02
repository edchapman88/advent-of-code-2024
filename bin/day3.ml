open Lib

let line_mapper _ln = failwith "todo"

let () =
  let lns = Parsing.Text.seq_of_lns "./puzzles/day3.exp" in
  let _x = Seq.map line_mapper lns in
  ()
