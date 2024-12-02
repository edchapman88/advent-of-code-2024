let string_of_int_seq seq =
  let seq = Seq.memoize seq in
  let rec aux str xs =
    match Seq.uncons xs with
    | Some (x, xs') -> aux (Printf.sprintf "%s %i," str x) xs'
    | None -> str
  in
  aux "" seq

let pairwise_cond predicate xs =
  let xs = Seq.memoize xs in
  let xs_peeked = Seq.drop 1 xs in
  Seq.for_all2 predicate xs xs_peeked
