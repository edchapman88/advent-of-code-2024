(** A grid-interpreted sequence. Efficient for operations on 'wrapping' grids. *)

type pos = int
(** Position in the sequence. [0] is top left of the grid. [w-1] is top right, where [w] is the grid width. *)

type loc = int * int
(** Grid location. [(x,y)], where [(0,0)] is top-left. *)

type 'a t = {
  size : int * int;  (** Grid dimensions, [w,h]. *)
  seq : 'a list;  (** The sequence itself. *)
}

val of_lists : 'a list list -> 'a t
(** For [of_lists lss], [lss] must be a list of rows, where the first row is the top row. The first element in each row is the left-most. *)

val pos_of_loc : size:int * int -> loc:int * int -> pos
(** [pos_of_loc ~size:(w,h) ~loc:(x,y)] where [x] increases right-wards, and [y] increases down-wards (i.e. [(0,0)] is top-left). *)

val loc_of_pos : size:int * int -> pos:pos -> loc
(** See [pos_of_loc]. *)

val move_n : n:int -> vec:int * int -> grid:'a t -> loc -> loc
(** Move a grid location in the direction of the vector [n] times on the [grid]. [vec] is [(x,y)], where down is positive y (same interpretation as grid locations, [loc]). *)
