type 'a t = 'a CCZipper.t CCZipper.t
(** A column of rows. *)

type dir =
  | Up
  | Down
  | Left
  | Right

let of_seq_seq xxs =
  let zipper_of_seq xs = xs |> List.of_seq |> CCZipper.make in
  xxs |> Seq.map @@ zipper_of_seq |> zipper_of_seq

let of_list_list lls = lls |> List.map @@ CCZipper.make |> CCZipper.make

let map f gd =
  let map_zp f zp = zp |> CCZipper.to_list |> List.map @@ f in
  gd |> map_zp @@ map_zp f |> of_list_list

let _position gd =
  let pos_zp zp = List.length (fst zp) in
  let row_pos = gd |> CCZipper.focused |> Option.get |> pos_zp in
  let column_pos = pos_zp gd in
  (column_pos, row_pos)

(*let move_exn dir (gd:'a t) = *)
(*let open CCZipper in*)
(*let pos = position gd in*)
(*match dir with*)
(*| Up -> let new_row = left_exn gd |> focused |> Option.get_exn in match (position new_row |> snd) - (pos |> snd) *)
