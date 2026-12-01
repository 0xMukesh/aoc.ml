open Base
open Core

let multiply_keys list = List.fold list ~init:1 ~f:(fun acc (k, _) -> acc * k)

let solve ~input =
  let data = Utils.read_lines ~path:input in
  let counts =
    List.fold
      data
      ~init:(Map.empty (module Int))
      ~f:(fun acc key ->
        let key = Int.of_string key in
        Map.update acc key ~f:(fun value ->
          match value with
          | None -> 1
          | Some v -> v + 1))
  in
  let sorted =
    Map.to_alist counts
    |> List.sort ~compare:(fun (k1, v1) (k2, v2) ->
      let by_value = Int.compare v2 v1 in
      if by_value <> 0 then by_value else Int.compare k1 k2)
  in
  let part_01 = List.take sorted 3 |> multiply_keys in
  let part_02 = List.take (List.rev sorted) 3 |> multiply_keys in
  Solution.make ~f:Int.to_string ~part_01 ~part_02
;;
