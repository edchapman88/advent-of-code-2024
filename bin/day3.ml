open Lib

let line_mapper ln = failwith "todo"

let seq_of_levels () =
  let lns = Parsing.Text.seq_of_lns "./puzzles/day3.exp" in
  Seq.map line_mapper lns
