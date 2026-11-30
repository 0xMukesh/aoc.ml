open Base
open Core
open Stdio

type intcode_parameter_mode =
  | Position
  | Immediate
  | Relative
[@@deriving enum, eq]

type double_params_mode = intcode_parameter_mode * intcode_parameter_mode [@@deriving eq]

type triple_params_mode =
  intcode_parameter_mode * intcode_parameter_mode * intcode_parameter_mode
[@@deriving eq]

type intcode_ops =
  | Add of triple_params_mode
  | Multiply of triple_params_mode
  | Input of intcode_parameter_mode
  | Output of intcode_parameter_mode
  | JumpIfTrue of double_params_mode
  | JumpIfFalse of double_params_mode
  | LessThan of triple_params_mode
  | Equals of triple_params_mode
  | AdjustRelativeBase of intcode_parameter_mode
  | Halt
[@@deriving eq]

type intcode_error =
  | Memory_out_of_bounds of int
  | Unknown_opcode of int
  | Unknown_param_mode of int
  | Missing_input
[@@deriving show]

type intcode_status =
  | Halted
  | Waiting

type intcode_result = intcode_status * int * int list

let ( let* ) result f = Result.bind result ~f

let parse_op op =
  let base = op % 100 in
  let mode n =
    let divisor =
      match n with
      | 1 -> 100
      | 2 -> 1_000
      | _ -> 10_000
    in
    let value = op / divisor % 10 in
    match intcode_parameter_mode_of_enum value with
    | Some enum -> Ok enum
    | None -> Error (Unknown_param_mode value)
  in
  let one f =
    let* a = mode 1 in
    Ok (f a)
  in
  let two f =
    let* a = mode 1 in
    let* b = mode 2 in
    Ok (f (a, b))
  in
  let three f =
    let* a = mode 1 in
    let* b = mode 2 in
    let* c = mode 3 in
    Ok (f (a, b, c))
  in
  match base with
  | 1 -> three (fun p -> Add p)
  | 2 -> three (fun p -> Multiply p)
  | 3 -> one (fun p -> Input p)
  | 4 -> one (fun p -> Output p)
  | 5 -> two (fun p -> JumpIfTrue p)
  | 6 -> two (fun p -> JumpIfFalse p)
  | 7 -> three (fun p -> LessThan p)
  | 8 -> three (fun p -> Equals p)
  | 9 -> one (fun p -> AdjustRelativeBase p)
  | 99 -> Ok Halt
  | _ -> Error (Unknown_opcode base)
;;

let run_intcode ?(inputs = []) program ~pc =
  let memory = ref (Array.copy program) in
  let inputs = ref inputs in
  let outputs = ref [] in
  let relative_base = ref 0 in

  let check_addr addr =
    if addr < 0
    then Error (Memory_out_of_bounds addr)
    else (
      let len = Array.length !memory in
      if addr >= len
      then (
        let new_len = Int.max (addr + 1) (len * 2) in
        let extended = Array.create ~len:new_len 0 in
        Array.blit ~src:!memory ~src_pos:0 ~dst:extended ~dst_pos:0 ~len;
        memory := extended);
      Ok ())
  in

  let read addr =
    let* () = check_addr addr in
    Ok !memory.(addr)
  in

  let write addr value =
    let* () = check_addr addr in
    !memory.(addr) <- value;
    Ok ()
  in

  let resolve_param mode offset =
    let* raw = read offset in
    match mode with
    | Position -> read raw
    | Immediate -> Ok raw
    | Relative -> read (!relative_base + raw)
  in

  let resolve_addr mode offset =
    let* raw = read offset in
    match mode with
    | Position -> Ok raw
    | Immediate -> Error (Unknown_param_mode 1)
    | Relative -> Ok (!relative_base + raw)
  in

  let handle_binary pc (m1, m2, m3) ~f =
    let* a = resolve_param m1 (pc + 1) in
    let* b = resolve_param m2 (pc + 2) in
    let* dest = resolve_addr m3 (pc + 3) in
    let result = f a b in
    let* () = write dest result in
    Ok (pc + 4)
  in

  let handle_input pc mode =
    let* dest = resolve_addr mode (pc + 1) in
    match !inputs with
    | [] -> Error Missing_input
    | v :: rest ->
      inputs := rest;
      let* () = write dest v in
      Ok (pc + 2)
  in

  let handle_output pc mode =
    let* value = resolve_param mode (pc + 1) in
    outputs := value :: !outputs;
    Ok (pc + 2)
  in

  let handle_jump pc (m1, m2) ~f =
    let* cond = resolve_param m1 (pc + 1) in
    let* jump_to = resolve_param m2 (pc + 2) in
    if f cond then Ok jump_to else Ok (pc + 3)
  in

  let handle_adjust_relative_base pc mode =
    let* value = resolve_param mode (pc + 1) in
    relative_base := !relative_base + value;
    Ok (pc + 2)
  in

  let rec loop pc =
    let* raw_op = read pc in
    let* op = parse_op raw_op in
    match op with
    | Halt -> Ok (Halted, pc)
    | Input _ when List.is_empty !inputs -> Ok (Waiting, pc)
    | _ ->
      let* pc =
        match op with
        | Add modes -> handle_binary pc modes ~f:( + )
        | Multiply modes -> handle_binary pc modes ~f:( * )
        | Input mode -> handle_input pc mode
        | Output mode -> handle_output pc mode
        | JumpIfTrue modes -> handle_jump pc modes ~f:(fun x -> x <> 0)
        | JumpIfFalse modes -> handle_jump pc modes ~f:(fun x -> x = 0)
        | LessThan modes -> handle_binary pc modes ~f:(fun x y -> if x < y then 1 else 0)
        | Equals modes -> handle_binary pc modes ~f:(fun x y -> if x = y then 1 else 0)
        | AdjustRelativeBase mode -> handle_adjust_relative_base pc mode
        | _ -> assert false
      in
      loop pc
  in
  match loop pc with
  | Ok (status, pc) -> Ok (status, pc, List.rev !outputs)
  | Error err -> Error err
;;

let run_intcode_exn ?inputs program ~pc ~(f : intcode_result -> 'a) =
  match run_intcode program ~pc ?inputs with
  | Ok result -> f result
  | Error err -> failwith @@ sprintf "Failed to run intcode: %s" (show_intcode_error err)
;;
