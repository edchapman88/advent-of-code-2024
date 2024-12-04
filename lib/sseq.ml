let string_of_int_seq seq =
  let seq = Seq.memoize seq in
  let rec aux str xs =
    match Seq.uncons xs with
    | Some (x, xs') -> aux (Printf.sprintf "%s %i," str x) xs'
    | None -> str
  in
  aux "" seq

(** [pairwise_all pred xs] applies the predicate function [pred] to all consecutive pairs of elements in the sequence [xs], returning true iff all pairs satisfy the predicate. *)
let pairwise_all predicate xs =
  let xs = Seq.memoize xs in
  let xs_peeked = Seq.drop 1 xs in
  Seq.for_all2 predicate xs xs_peeked

module Gseq = struct
  type 'a t = int * 'a Seq.t
  (** A tuple: the width of the grid (periodicity in the sequence), and the sequence itself. *)

  let of_seq period xs = (period, xs)

  let of_seq_seq xss =
    let xss = Seq.memoize xss in
    let period = Seq.uncons xss |> Option.get |> fst |> Seq.length in
    (period, Seq.concat xss)

  type axis =
    | Horizontal
    | Vertical
    | PosDiag
    | NegDiag

  let stride_of_axis period axis =
    match axis with
    | Horizontal -> 1
    | Vertical -> period
    | PosDiag -> period - 1
    | NegDiag -> period + 1

  let fst_cnk_len_of_axis period axis =
    match axis with
    | Horizontal -> period
    | Vertical -> Int.max_int
    | PosDiag -> 1
    | NegDiag -> period

  (** Apply a horizontal boundary condition by chunking the unbraided sequences. *)
  let first_chunk_len period var_idx stride =
    period + var_idx + (var_idx * (period - stride))

  let chunk cnk_len xs =
    let rec aux acc xs =
      if Seq.is_empty xs then List.rev acc |> List.to_seq
      else
        let cnk = Seq.take cnk_len xs in
        let xs' = Seq.drop (Seq.length cnk) xs in
        aux (cnk :: acc) xs'
    in
    aux [] xs

  (** Return a new braid with a no-horizontal-wrap boundary condition applied. *)
  let no_wrap period axis braid =
    let stride = stride_of_axis period axis in
    let braid_no_wrap =
      braid
      |> Seq.mapi @@ fun i strand ->
         let fst_cnk_len =
           fst_cnk_len_of_axis period axis + (i * (period - stride))
         in
         let fst_cnk = Seq.take fst_cnk_len strand in
         let rest = Seq.drop fst_cnk_len strand in
         Seq.cons fst_cnk (chunk period rest)
    in
    Seq.concat braid_no_wrap

  let to_braid axis gseq =
    let period, xs = gseq in
    let xs = Seq.memoize xs in
    let stride = stride_of_axis period axis in
    let n_braids = stride in
    let braid_start_idxs = Seq.ints 0 |> Seq.take @@ n_braids in
    let includes start_idx =
      Seq.mapi @@ fun i x ->
      if (i - start_idx) mod stride == 0 then Some x else None
    in
    braid_start_idxs
    |> Seq.map @@ fun start_idx -> Seq.filter_map Fun.id (includes start_idx xs)
end
