let all_pairs_with_hd hd tail = tail |> List.map @@ fun ti -> (hd, ti)

let all_pairs ls =
  let rec aux acc ls =
    match ls with
    | [] -> acc
    | hd :: tail ->
        let ords = all_pairs_with_hd hd tail in
        aux (acc @ ords) tail
  in
  aux [] ls
