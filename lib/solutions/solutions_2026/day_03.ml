open Base
open Core
open Stdio

let count_squares data ~count_rotated =
  let n_rows = Array.length data in
  let n_cols = String.length data.(0) in
  let is_out_of_bounds i j = i < 0 || j < 0 || i >= n_rows || j >= n_cols in
  let all_same ch a b c = Char.equal ch a && Char.equal ch b && Char.equal ch c in
  let max_side_length = min n_rows n_cols in
  let max_dr = if count_rotated then max_side_length - 1 else 0 in
  Array.foldi data ~init:0 ~f:(fun i acc row ->
    String.foldi row ~init:acc ~f:(fun j acc ch ->
      if Char.equal ch '#'
      then (
        let rec loop acc dr dc =
          (* For counting non-rotated squares only, dr = 0 *)
          if dr > max_dr
          then acc
          else if dc >= max_side_length
          then loop acc (dr + 1) 1
          else (
            (* Ref: https://files.0xc84.fyi/dump/aoc-y26d03p02.png *)
            let vi, vj = dr, dc in
            let wi, wj = -dc, dr in
            let ai, aj = i + vi, j + vj in
            let bi, bj = i + wi, j + wj in
            let ci, cj = i + vi + wi, j + vj + wj in
            let acc =
              if
                is_out_of_bounds ai aj || is_out_of_bounds bi bj || is_out_of_bounds ci cj
              then acc
              else if all_same ch data.(ai).[aj] data.(bi).[bj] data.(ci).[cj]
              then acc + 1
              else acc
            in
            loop acc dr (dc + 1))
        in
        loop acc 0 1)
      else acc))
;;

let solve ~input =
  let data = Utils.read_lines ~path:input |> Array.of_list in
  let part_01 = count_squares data ~count_rotated:false in
  let part_02 = count_squares data ~count_rotated:true in
  Solution.make ~f:Int.to_string ~part_01 ~part_02
;;
