open Base
open Core
open Stdio

module Point = struct
  module T = struct
    type t = int * int [@@deriving compare, sexp]
  end

  include T
  include Comparator.Make (T)
end

let count_squares trees set ~count_rotated =
  let check (x1, y1) (x2, y2) =
    let dr = x2 - x1 in
    let dc = y2 - y1 in
    (if count_rotated then true else abs dr = abs dc)
    && (dr + dc) % 2 = 0
    && Set.mem set (x1 + ((dr + dc) / 2), y1 + ((dc - dr) / 2))
    && Set.mem set (x1 + ((dr - dc) / 2), y1 + ((dc + dr) / 2))
  in
  let rec loop acc p1 tl =
    let acc =
      List.fold tl ~init:acc ~f:(fun acc p2 -> if check p1 p2 then acc + 1 else acc)
    in
    match tl with
    | p1 :: tl -> loop acc p1 tl
    | _ -> acc / 2
  in
  match trees with
  | hd :: tl -> loop 0 hd tl
  | _ -> failwith "no trees found"
;;

let solve ~input =
  let data = Utils.read_lines ~path:input |> Array.of_list in
  let trees =
    Array.foldi data ~init:[] ~f:(fun i acc row ->
      String.foldi row ~init:acc ~f:(fun j acc ch ->
        if Char.equal ch '#' then (i, j) :: acc else acc))
  in
  let set = Set.of_list (module Point) trees in
  let part_01 = count_squares trees set ~count_rotated:false in
  let part_02 = count_squares trees set ~count_rotated:true in
  Solution.make ~f:Int.to_string ~part_01 ~part_02
;;
