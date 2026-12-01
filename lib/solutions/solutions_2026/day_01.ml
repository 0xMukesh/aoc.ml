open Base

let multiply_keys list = List.fold list ~init:1 ~f:(fun acc (k, _) -> acc * k)

let solve ~input =
  let sorted =
    Utils.read_lines ~path:input
    |> List.map ~f:Int.of_string
    |> List.sort_and_group ~compare:Int.compare
    |> List.map ~f:(fun group -> List.hd_exn group, List.length group)
    |> List.sort ~compare:(fun (k1, v1) (k2, v2) ->
      let value_compare = Int.compare v1 v2 in
      if value_compare <> 0 then value_compare else Int.compare k1 k2)
  in
  let part_01 = List.take sorted 3 |> multiply_keys in
  let part_02 = List.take (List.rev sorted) 3 |> multiply_keys in
  Solution.make ~f:Int.to_string ~part_01 ~part_02
;;
