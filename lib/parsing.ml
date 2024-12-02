module SString = struct
  (** [is_not_empty s] returns true if and only if the string s is not the empty string. *)
  let is_not_empty s = String.equal "" s |> Bool.not

  (** [ws_split s] splits the string s on whitespace, removing all whitespace in the process. *)
  let ws_split s = s |> String.trim |> String.split_on_char ' ' |> List.filter is_not_empty
end

module Text = struct
  (** [seq_of_lns path] returns a lazily evaluated sequence of the lines in the text file at [path]. *)
  let seq_of_lns path =
    let ic = open_in path in
    Seq.of_dispenser @@ fun () ->
    try Some (input_line ic)
    with e -> if e == End_of_file then None else raise e
end
