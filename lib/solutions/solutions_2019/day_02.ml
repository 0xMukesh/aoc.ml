open Base
open Stdio
open Core

type search_error =
  | Search_out_of_bounds of int
  | No_pair_found
[@@deriving show]

let run_modified_intcode input =
  input.(1) <- 12;
  input.(2) <- 2;

  Utils.run_intcode input ~pc:0
;;

let find_suitable_pairs input ~desired_result =
  let rec search noun verb =
    if noun > 99
    then Error No_pair_found
    else if verb > 99
    then search (noun + 1) 0
    else (
      let program = Array.copy input in
      program.(1) <- noun;
      program.(2) <- verb;

      match Utils.run_intcode program ~pc:0 with
      | Ok _ ->
        if program.(0) = desired_result then Ok (noun, verb) else search noun (verb + 1)
      | Error (Memory_out_of_bounds position) -> Error (Search_out_of_bounds position)
      | Error (Unknown_opcode _) -> search noun (verb + 1)
      | _ -> assert false)
  in
  search 0 0
;;

let solve ~input =
  let data = Utils.read_intcode_input_from_file ~path:input in
  let part_01 =
    let program = Array.copy data in
    match run_modified_intcode program with
    | Ok _ -> program.(0)
    | Error err -> failwith @@ sprintf "Error: %s" (Utils.show_intcode_error err)
  in
  let part_02 =
    match find_suitable_pairs data ~desired_result:19690720 with
    | Ok (noun, verb) -> (100 * noun) + verb
    | Error err -> failwith @@ sprintf "Error: %s" (show_search_error err)
  in
  Solution.make ~f:Int.to_string ~part_01 ~part_02
;;
