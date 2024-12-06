(** Take the first two elements of a list and return as a tuple. Lists with fewer than 2 elements raise an exception. *)
let head_pair_of_list ls =
  match ls with
  | [] -> failwith "list was empty"
  | fst :: tail -> (
      match tail with
      | snd :: _rest -> (fst, snd)
      | [] -> failwith "list only had one element")

(** [map f pair] applies [f] to both the [fst] and [snd] element of the [pair], returning [(f fst, f snd)]. *)
let map f pair =
  let fst, snd = pair in
  (f fst, f snd)

let print_pair el_printer pair =
  print_string "\n(";
  el_printer (fst pair);
  print_string ",";
  el_printer (snd pair);
  print_string ")\n"
