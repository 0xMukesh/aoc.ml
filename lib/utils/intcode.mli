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

val run_intcode
  :  ?inputs:int list
  -> int array
  -> pc:int
  -> (intcode_result, intcode_error) Result.t

val run_intcode_exn
  :  ?inputs:int list
  -> int array
  -> pc:int
  -> f:(intcode_result -> 'a)
  -> 'a
