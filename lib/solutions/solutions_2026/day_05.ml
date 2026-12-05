open Base
open Stdio
open Core

type button =
  | Append of int
  | Multiply of int
  | Divide of int
  | Replace of (int * int)
  | Octal
  | Backspace
[@@deriving show]

let parse_input input =
  let data = Utils.read_lines ~path:input in
  let rec parse l acc =
    match l with
    | hd :: tl ->
      let parse_digit_char c = Int.of_string @@ Char.to_string c in
      let button =
        match hd with
        | "oct" -> Octal
        | "bksp" -> Backspace
        | x when Char.equal hd.[0] '*' -> Multiply (parse_digit_char hd.[1])
        | x when Char.equal hd.[0] '/' -> Divide (parse_digit_char hd.[1])
        | x when Char.compare hd.[0] '0' >= 0 && Char.compare hd.[0] '9' <= 0 ->
          if String.length hd > 1 && Char.equal hd.[1] '-'
          then Replace (parse_digit_char hd.[0], parse_digit_char hd.[3])
          else Append (parse_digit_char hd.[0])
        | _ -> failwith @@ sprintf "unknown button input: %s" hd
      in
      parse tl (button :: acc)
    | _ -> List.rev acc
  in
  match data with
  | hd :: [] ->
    let hd = String.substr_replace_all hd ~pattern:"[" ~with_:"" in
    let hd = String.substr_replace_all hd ~pattern:"]" ~with_:"" in
    let parts = String.split hd ~on:' ' in
    parse parts []
  | _ -> failwith "expected only a single line in the input file"
;;

let apply_button button current =
  match button with
  | Append digit -> (current * 10) + digit
  | Multiply digit -> current * digit
  | Divide digit -> current / digit
  | Replace (a, b) ->
    let str =
      Int.to_string current
      |> String.substr_replace_all ~pattern:(Int.to_string a) ~with_:(Int.to_string b)
    in
    Int.of_string str
  | Octal -> Printf.sprintf "%o" current |> Int.of_string
  | Backspace -> current / 10
;;

let apply_all_buttons buttons reached ~guard =
  Set.fold reached ~init:reached ~f:(fun acc x ->
    List.fold buttons ~init:acc ~f:(fun acc b ->
      let result = apply_button b x in
      if guard result then Set.add acc result else acc))
;;

let bounded buttons ~n =
  let rec loop n reached =
    if n <= 0
    then reached
    else (
      let next = apply_all_buttons buttons reached ~guard:(Fn.const true) in
      loop (n - 1) next)
  in
  let reached = loop n (Set.singleton (module Int) 0) in
  Set.fold reached ~init:0 ~f:( + )
;;

let unbounded buttons =
  let rec loop prev_len reached =
    if Set.length reached = prev_len
    then reached
    else (
      let next = apply_all_buttons buttons reached ~guard:(fun x -> x <= 9999) in
      loop (Set.length reached) next)
  in
  let reached = loop (-1) (Set.singleton (module Int) 0) in
  Set.fold reached ~init:0 ~f:( + )
;;

let solve ~input =
  let buttons = parse_input input in
  let part_01 = bounded buttons ~n:3 in
  let part_02 = unbounded buttons in
  Solution.make ~f:Int.to_string ~part_01 ~part_02
;;
