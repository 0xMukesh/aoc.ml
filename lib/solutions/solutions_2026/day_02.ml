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
  let part_01, _ =
    List.fold colors ~init:(0, 0) ~f:(fun (acc, prev) idx ->
      acc + ((idx - prev - 1) % 6) + 1, idx)
  in
  let counts =
    List.fold
      colors
      ~init:(Map.empty (module Int))
      ~f:(fun map idx ->
        Map.update map idx ~f:(fun o ->
          match o with
          | None -> 1
          | Some v -> v + 1))
  in
  let part_02, _, _ =
    List.fold colors ~init:(0, 0, counts) ~f:(fun (acc, prev, counts) idx ->
      let rec next d =
        if d < 1 then failwith @@ sprintf "couldn't find next waypoint for index: %d" idx;
        let waypoint = (idx + d) % 6 in
        match Map.find counts waypoint with
        | None | Some 0 -> next (d - 1)
        | Some v -> d, waypoint, Map.set counts ~key:waypoint ~data:(v - 1)
      in
      let d, color, counts = next 6 in
      acc + d, color, counts)
  in
  Solution.make ~f:Int.to_string ~part_01 ~part_02
;;
