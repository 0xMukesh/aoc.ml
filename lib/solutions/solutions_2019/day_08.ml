open Base
open Core
open Stdio

let transpose layers =
  let rec loop rows acc =
    match rows with
    (* At the end, the grid would look like [[]; []; []; ...]. That is why `[] :: _` case is present *)
    | [] | [] :: _ -> List.rev acc
    | _ ->
      let heads = List.map rows ~f:List.hd_exn in
      let tails = List.map rows ~f:List.tl_exn in
      loop tails (heads :: acc)
  in
  loop layers []
;;

let calculate_checksum layers =
  let process_row row =
    List.fold row ~init:(0, 0, 0) ~f:(fun (zero, one, two) c ->
      match c with
      | '0' -> zero + 1, one, two
      | '1' -> zero, one + 1, two
      | '2' -> zero, one, two + 1
      | _ -> zero, one, two)
  in
  let _, result =
    List.fold layers ~init:(Int.max_value, 0) ~f:(fun (least_zero, result) row ->
      let zero, one, two = process_row row in
      if zero < least_zero then zero, one * two else least_zero, result)
  in
  result
;;

let decode_image layers =
  let transpose = transpose layers in
  List.map transpose ~f:(fun row ->
    List.fold row ~init:'2' ~f:(fun acc c ->
      if not (Char.equal acc '2') then acc else if not (Char.equal c '2') then c else acc))
;;

let print_image image (w, h) =
  List.iteri image ~f:(fun i c ->
    let to_print =
      match c with
      | '0' -> ' '
      | '1' -> '#'
      | _ -> failwith @@ sprintf "found unknown color at index: %d" i
    in
    Out_channel.output_char stdout to_print;
    if (i + 1) mod w = 0 then Out_channel.output_char stdout '\n')
;;

let solve ~input =
  let data = Utils.read_lines ~path:input |> List.hd_exn in
  let w, h = 25, 6 in
  let layers, _ =
    String.foldi data ~init:([], []) ~f:(fun i (layers, buffer) v ->
      let buffer = v :: buffer in
      if (i + 1) mod (w * h) = 0 then List.rev buffer :: layers, [] else layers, buffer)
  in
  let layers = List.rev layers in
  let part_01 = calculate_checksum layers |> Int.to_string in
  let part_02 = decode_image layers in
  print_image part_02 (w, h);
  Solution.make ~f:Fn.id ~part_01 ~part_02:"It can be seen in the output"
;;
