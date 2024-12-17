type operand =
  | Literal of int
  | Combo of int

type op =
  | Adv of operand
  | Bxl of operand
  | Bst of operand
  | Jnz of operand
  | Bxc of operand
  | Out of operand
  | Bdv of operand
  | Cdv of operand

let op_of_code ~opcode operand =
  match opcode with
  | 0 -> Adv (Combo operand)
  | 1 -> Bxl (Literal operand)
  | 2 -> Bst (Combo operand)
  | 3 -> Jnz (Literal operand)
  | 4 -> Bxc (Literal operand)
  | 5 -> Out (Combo operand)
  | 6 -> Bdv (Combo operand)
  | 7 -> Cdv (Combo operand)
  | opcode -> failwith (Printf.sprintf "invalid opcode: %i" opcode)

type registers = {
  a : int;
  b : int;
  c : int;
  ip : int;
}

module RegSet = Set.Make (struct
  type t = registers

  let compare { a = xa; b = xb; c = xc; ip = xip }
      { a = ya; b = yb; c = yc; ip = yic } =
    match Stdlib.compare xa ya with
    | 0 -> (
        match Stdlib.compare xb yb with
        | 0 -> (
            match Stdlib.compare xc yc with
            | 0 -> Stdlib.compare xip yic
            | c -> c)
        | c -> c)
    | c -> c
end)

let operand_of_op op =
  match op with
  | Adv operand
  | Bxl operand
  | Bst operand
  | Jnz operand
  | Bxc operand
  | Out operand
  | Bdv operand
  | Cdv operand ->
      operand

let resolve_operand ~registers op =
  match operand_of_op op with
  | Literal x -> x
  | Combo x -> (
      if x <= 3 then x
      else
        match x with
        | 4 -> registers.a
        | 5 -> registers.b
        | 6 -> registers.c
        | operand -> failwith (Printf.sprintf "operand error: %i" operand))

let pow_of_2 x =
  let rec aux acc x = if x = 0 then acc else aux (2 * acc) (x - 1) in
  aux 1 x

let exec_op op registers =
  let operand = resolve_operand ~registers op in
  let registers' =
    match op with
    | Adv _ ->
        {
          registers with
          a = registers.a / pow_of_2 operand;
          ip = registers.ip + 2;
        }
    | Bdv _ ->
        {
          registers with
          b = registers.a / pow_of_2 operand;
          ip = registers.ip + 2;
        }
    | Cdv _ ->
        {
          registers with
          c = registers.a / pow_of_2 operand;
          ip = registers.ip + 2;
        }
    | Bxl _ ->
        { registers with b = registers.b lxor operand; ip = registers.ip + 2 }
    | Bst _ -> { registers with b = operand mod 8; ip = registers.ip + 2 }
    | Jnz _ ->
        (*Printf.printf "jumping to %i" operand;*)
        if registers.a = 0 then { registers with ip = registers.ip + 2 }
        else { registers with ip = operand }
    | Bxc _ ->
        {
          registers with
          b = registers.b lxor registers.c;
          ip = registers.ip + 2;
        }
    | Out _ ->
        (*Printf.printf "out: %i\n" (operand mod 8);*)
        { registers with ip = registers.ip + 2 }
  in
  match op with
  | Out _ -> (registers', Some (operand mod 8))
  | _ -> (registers', None)

let parse_program () =
  let open Re in
  let regex =
    [
      str "Register A: ";
      group (rep digit);
      opt (rep space);
      str "Register B: ";
      group (rep digit);
      opt (rep space);
      str "Register C: ";
      group (rep digit);
      opt (rep space);
      str "Program: ";
      group (rep print);
      opt (rep space);
    ]
    |> seq |> compile |> all
  in
  Core.In_channel.read_all "./puzzles/day17.txt" |> regex |> fun g ->
  let g = List.hd g in
  let get pos = Re.Group.get g pos |> int_of_string in
  let program =
    Re.Group.get g 4 |> String.split_on_char ',' |> List.map int_of_string
  in
  ({ a = get 1; b = get 2; c = get 3; ip = 0 }, program)

type terminal =
  | Halt of int list
  | Loop of RegSet.t

let in_hist ~hist registers = Option.is_some (RegSet.find_opt registers hist)

let rec exec ~step ~out ~hist registers program =
  if in_hist ~hist registers then Loop hist
  else
    let hist = RegSet.add registers hist in
    (*Printf.printf "step: %i\n" step;*)
    (*Unix.sleepf 0.1;*)
    (*if step > 27 then print_registers registers;*)
    (*flush stdout;*)
    let ip = registers.ip in
    if ip >= List.length program then Halt (List.rev out)
    else
      let opcode = List.nth program registers.ip in
      let operand = List.nth program (registers.ip + 1) in
      let registers', output = exec_op (op_of_code ~opcode operand) registers in
      let out =
        match output with
        | None -> out
        | Some num -> num :: out
      in
      exec ~step:(step + 1) ~out ~hist registers' program

let string_of_program p =
  "[" ^ List.fold_left (fun acc el -> acc ^ "," ^ string_of_int el) "" p ^ "]"

(* Part 1. *)
let () =
  let registers, program = parse_program () in
  match exec ~step:0 ~out:[] ~hist:RegSet.empty registers program with
  | Halt output ->
      Printf.printf "part 1: halted with %s\n" (string_of_program output)
  | Loop _ -> print_endline "part 1: looping"

let a_dash a = a mod 8 lxor 5 lxor 6 lxor (a / pow_of_2 (a mod 8 lxor 5))
let range_ls start endd = List.init (endd - start) (fun i -> i + start)

let search program =
  let targets = List.rev program in
  let rec aux poss_as targets =
    match targets with
    | [] -> poss_as
    | target :: next_targets ->
        let prev_poss_as =
          poss_as
          |> List.fold_left
               (fun acc a ->
                 let prev_a_min, prev_a_max = (8 * a, 8 * (a + 1)) in
                 let poss_prev_a =
                   range_ls prev_a_min prev_a_max
                   |> List.filter (fun a -> (a_dash a - target) mod 8 = 0)
                 in
                 acc @ poss_prev_a)
               []
        in
        aux prev_poss_as next_targets
  in
  aux [ 0 ] targets

(* Part 2. *)
let () =
  let _, program = parse_program () in
  search program |> List.sort Stdlib.compare |> List.hd
  |> Printf.printf "part 2: %i"
