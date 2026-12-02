open Base
open Core

let color_to_int c =
  match c with
  | 'r' -> 0
  | 'o' -> 1
  | 'y' -> 2
  | 'g' -> 3
  | 'b' -> 4
  | 'v' -> 5
  | _ -> failwith @@ sprintf "unknown color: %c" c
;;

let solve ~input =
  let colors =
    Utils.read_lines ~path:input
    |> List.hd_exn
    |> String.to_list
    |> List.map ~f:color_to_int
  in
  let part_01 =
    List.fold colors ~init:(0, 0) ~f:(fun (acc, prev) idx ->
      acc + ((idx - prev - 1) % 6) + 1, idx)
    |> fst
  in
  (* Very neat little trick! *)
  let max_index = List.fold colors ~init:0 ~f:Int.max in
  let part_02 = (List.length colors * 6) - max_index in
  Solution.make ~f:Int.to_string ~part_01 ~part_02
;;
