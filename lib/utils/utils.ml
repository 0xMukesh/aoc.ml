open Base
open Stdio
include Intcode

let read_lines ~(path : string) =
  In_channel.read_lines path |> List.filter ~f:(fun l -> not (String.is_empty l))
;;

let read_intcode_input_from_file ~(path : string) =
  match read_lines ~path with
  | [] -> Array.of_list []
  | x :: _ -> String.split ~on:',' x |> List.map ~f:Int.of_string |> Array.of_list
;;

let fold_by
      (l : 'a list)
      ~(init : 'acc)
      ~(f : 'a -> 'acc)
      ~(combine : 'acc -> 'acc -> 'acc)
  =
  List.fold l ~init ~f:(fun acc a -> combine acc (f a))
;;
