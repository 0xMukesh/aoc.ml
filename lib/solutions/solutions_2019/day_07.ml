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

let extract_output_exn outputs =
  List.hd outputs |> Option.value_exn ~message:"Received no output signal"
;;

type amp =
  { mem : int array
  ; mutable pc : int
  ; mutable halted : bool
  }

let make_amp program = { mem = Array.copy program; pc = 0; halted = false }

let step amp inputs =
  match Utils.run_intcode amp.mem ~inputs ~pc:amp.pc with
  | Ok (status, pc, outputs) ->
    amp.pc <- pc;
    (match status with
     | Utils.Halted -> amp.halted <- true
     | Utils.Waiting -> ());
    List.last outputs
  | Error err ->
    failwith @@ sprintf "Failed to run intcode: %s" (Utils.show_intcode_error err)
;;

let run_without_feedback_loop ~program phases =
  List.fold phases ~init:0 ~f:(fun signal phase ->
    let amp = make_amp program in
    step amp [ phase; signal ] |> Option.value_exn ~message:"Received no output signal")
;;

let run_with_feedback_loop ~program phases =
  let amps = List.map phases ~f:(fun _ -> make_amp program) in
  let first_round =
    List.fold2_exn amps phases ~init:0 ~f:(fun signal amp phase ->
      step amp [ phase; signal ] |> Option.value ~default:signal)
  in
  let rec loop signal =
    let signal =
      List.fold amps ~init:signal ~f:(fun s amp ->
        (* The phase for each of the amplifiers are passed only once *)
        (* Ref: "Provide each amplifier its phase setting at its first input instruction; all further input/output instructions are for signals." *)
        if amp.halted then s else step amp [ s ] |> Option.value ~default:s)
    in
    (* Wait until amplifier E is halted *)
    if (List.last_exn amps).halted then signal else loop signal
  in
  loop first_round
;;

let solve ~input =
  let data = Utils.read_intcode_input_from_file ~path:input in
  let partial = Utils.fold_by ~init:0 ~combine:Int.max in
  let part_01 =
    partial (permutations (List.range 0 5)) ~f:(run_without_feedback_loop ~program:data)
  in
  let part_02 =
    partial (permutations (List.range 5 10)) ~f:(run_with_feedback_loop ~program:data)
  in
  Solution.make ~f:Int.to_string ~part_01 ~part_02
;;
