open Base
open Stdio

let check_pattern_length line length =
  (* Slot refers to the index in the pattern sequence *)
  let rec loop slot offset color =
    if slot >= length
    then true
    else (
      let curr = slot + (offset * length) in
      if curr >= String.length line
      then loop (slot + 1) 0 '?'
      else if Char.equal line.[curr] '?'
      then loop slot (offset + 1) color
      else if Char.equal color '?'
      then loop slot (offset + 1) line.[curr]
      else if not (Char.equal color line.[curr])
      then false
      else loop slot (offset + 1) color)
  in
  loop 0 0 '?'
;;

let calculate_min_pattern_length line =
  let rec loop length =
    if check_pattern_length line length then length else loop (length + 1)
  in
  loop 1
;;

let solve ~input =
  let data = Utils.read_lines ~path:input in
  let part_01 =
    List.fold data ~init:0 ~f:(fun acc line -> acc + calculate_min_pattern_length line)
  in
  let part_02 = String.concat data |> calculate_min_pattern_length in
  Solution.make ~f:Int.to_string ~part_01 ~part_02
;;
