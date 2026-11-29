open Base
open Stdio
open Core

let drop_first_occurence l x =
  let rec loop l acc =
    match l with
    | [] -> acc
    | hd :: tl -> if hd = x then List.rev_append acc tl else loop tl (hd :: acc)
  in
  loop l []
;;

(* This is a bit confusing *)
let rec permutations l =
  match l with
  | [] -> [ [] ]
  | _ ->
    List.concat_map l ~f:(fun x ->
      let rest = drop_first_occurence l x in
      List.map (permutations rest) ~f:(fun p -> x :: p))
;;

let run_intcode ~program ~inputs =
  match Utils.run_intcode program ~inputs with
  | Error err ->
    failwith @@ sprintf "Failed to run intcode: %s" (Utils.show_intcode_error err)
  | Ok (_, outputs) -> List.hd outputs |> Option.value_exn ~message:"Found no outputs"
;;

let highest_signal_without_feedback_loop ~program ~phases =
  let rec loop input phases =
    match phases with
    | [] -> input
    | hd :: tl ->
      loop (run_intcode ~program:(Array.copy program) ~inputs:[ hd; input ]) tl
  in
  loop 0 phases
;;

let solve ~input =
  let data = Utils.read_intcode_input_from_file ~path:input in
  let perms = permutations (List.range 0 5) in
  let part_01 =
    List.fold perms ~init:0 ~f:(fun acc phases ->
      Int.max acc (highest_signal_without_feedback_loop ~program:data ~phases))
  in
  Solution.make ~f:Int.to_string ~part_01 ~part_02:0
;;
