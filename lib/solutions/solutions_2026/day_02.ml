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
  let data = Utils.read_lines ~path:input |> List.hd_exn in
  let part_01, _ =
    String.fold data ~init:(0, 0) ~f:(fun (acc, prev) c ->
      let idx = color_to_int c in
      let d =
        if idx = prev
        then 6
        else (
          let diff = idx - prev in
          if diff < 0 then 6 + diff else diff)
      in
      acc + d, idx)
  in
  let counts =
    String.fold
      data
      ~init:(Map.empty (module Int))
      ~f:(fun map c ->
        Map.update map (color_to_int c) ~f:(fun o ->
          match o with
          | None -> 1
          | Some v -> v + 1))
  in
  let part_02, _, _ =
    String.fold data ~init:(0, 0, counts) ~f:(fun (acc, prev, counts) c ->
      let idx = color_to_int c in
      let rec next d =
        if d < 1 then failwith @@ sprintf "couldn't find next waypoint for index: %d" idx;
        let color = (idx + d) % 6 in
        match Map.find counts color with
        | None | Some 0 -> next (d - 1)
        | Some v -> d, color, Map.set counts ~key:color ~data:(v - 1)
      in
      let d, color, counts = next 6 in
      acc + d, color, counts)
  in
  Solution.make ~f:Int.to_string ~part_01 ~part_02
;;
