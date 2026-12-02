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
  let part_02 =
    List.fold colors ~init:(0, 0, counts) ~f:(fun (acc, pos, counts) _ ->
      let rec next d =
        if d < 1 then failwith @@ sprintf "couldn't find next waypoint from: %d" pos;
        let waypoint = (pos + d) % 6 in
        match Map.find counts waypoint with
        | None | Some 0 -> next (d - 1)
        | Some v -> d, waypoint, Map.set counts ~key:waypoint ~data:(v - 1)
      in
      let d, waypoint, counts = next 6 in
      acc + d, waypoint, counts)
    |> fst3
  in
  Solution.make ~f:Int.to_string ~part_01 ~part_02
;;
