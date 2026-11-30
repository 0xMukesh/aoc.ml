open Core

let solve ~input =
  let data = Utils.read_intcode_input_from_file ~path:input in
  let partial = Utils.run_intcode_exn ~pc:0 ~f:(fun (_, _, outputs) -> outputs) in
  let part_01 = partial (Array.copy data) ~inputs:[ 1 ] in
  let part_02 = partial (Array.copy data) ~inputs:[ 5 ] in
  let formatter outputs =
    outputs |> List.map ~f:Int.to_string |> String.concat ~sep:"\n"
  in
  Solution.make ~f:formatter ~part_01 ~part_02
;;
