type loc = int * int

type dir =
  | Up
  | Right
  | Down
  | Left

type size = int * int

val size : 'a list list -> size
val off_grid : size -> loc -> bool
val on_grid : size -> loc -> bool
val ( +@ ) : loc -> loc -> loc
val ( -@ ) : loc -> loc -> loc
val delta : loc -> loc -> loc
val eq : loc -> loc -> bool
val all_positions : 'a -> 'a list list -> loc list
val fold : ('acc -> 'a -> 'acc) -> 'acc -> 'a list list -> 'acc
val mapi : (loc -> 'a -> 'b) -> 'a list list -> 'b list list
val foldi : ('acc -> loc -> 'a -> 'acc) -> 'acc -> 'a list list -> 'acc
val print_loc : loc -> unit
val at : 'a list list -> loc -> 'a
val move : loc -> dir -> loc
