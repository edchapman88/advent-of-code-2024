let rec gcd a b = if b = 0 then a else gcd b (a mod b)

let prog x total =
  let lambda = 40. /. float_of_int total in
  let x = float_of_int x *. lambda |> int_of_float in
  let rec aux n =
    print_string "#";
    if n > 0 then aux (n - 1)
  in
  print_string "[";
  aux x;
  print_endline "]";
  flush stdout
