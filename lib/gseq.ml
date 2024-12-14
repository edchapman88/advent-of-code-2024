type pos = int
type loc = int * int

type 'a t = {
  size : int * int;
  seq : 'a list;
}

let of_lists lss =
  let h = List.length lss in
  let w = List.length (List.hd lss) in
  let seq = List.concat lss in
  { size = (w, h); seq }

let pos_of_loc ~size ~loc =
  let w, _h = size in
  (* y=0 is the top row *)
  let x, y = loc in
  (y * w) + x

let loc_of_pos ~size ~pos =
  let w, _h = size in
  (pos mod w, pos / w)

let onto_grid ~grid pos =
  let w, h = grid.size in
  let max_pos = (w * h) - 1 in
  let offset = if pos < 0 then ((abs pos / max_pos) + 1) * max_pos else 0 in
  let pos = pos + offset in
  assert (pos >= 0);
  pos mod max_pos

let move_n ~n ~vec ~grid loc =
  let size = grid.size in
  let start_pos = pos_of_loc ~size ~loc in
  let delta = pos_of_loc ~size ~loc:vec in
  let off_grid_pos = start_pos + (n * delta) in
  Printf.printf "off grid: %i\n" off_grid_pos;
  let end_pos = onto_grid ~grid off_grid_pos in
  loc_of_pos ~size ~pos:end_pos
