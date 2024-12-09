(** Take the first two elements of a list and return as a tuple. Lists with fewer than 2 elements raise an exception. *)
let head_pair_of_list ls =
  match ls with
  | [] -> failwith "list was empty"
  | fst :: tail -> (
      match tail with
      | snd :: _rest -> (fst, snd)
      | [] -> failwith "list only had one element")

exception Odd_number

(** [pairs_of_list [a;b;c;d;]] is [[(a,b);(c,d)]]. Split the list into a list of pairs, where pairs are taken from the head of the list, successively. A list with an odd number of elements raises [Odd_number]. *)
let pairs_of_list ls =
  let rec aux acc ls =
    match ls with
    | [] -> List.rev acc
    | _fs :: [] -> raise Odd_number
    | fs :: sn :: rest -> aux ((fs, sn) :: acc) rest
  in
  aux [] ls

(** Like [pairs_of_list], but if the list has an odd number of elements, the 'remainder' (the last element) is returned as [Some 'a] in the second element of the returned tuple. *)
let pairs_of_list_r ls =
  let rec aux acc ls =
    match ls with
    | [] -> (List.rev acc, None)
    | fs :: [] -> (List.rev acc, Some fs)
    | fs :: sn :: rest -> aux ((fs, sn) :: acc) rest
  in
  aux [] ls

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
