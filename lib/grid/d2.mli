type 'a t

type dir =
  | Up
  | Down
  | Left
  | Right

val of_seq_seq : 'a Seq.t Seq.t -> 'a t
val of_list_list : 'a list list -> 'a t
val map : ('a -> 'b) -> 'a t -> 'b t

(*val move_exn : dir -> 'a t -> 'a t*)
