open Base

let solve ~input =
  let data = Utils.read_intcode_input_from_file ~path:input in
  let partial =
    Utils.run_intcode_exn ~pc:0 ~f:(fun (_, _, outputs) -> List.hd_exn outputs)
  in
  let part_01 = partial data ~inputs:[ 1 ] in
  let part_02 = partial data ~inputs:[ 2 ] in
  Solution.make ~f:Int.to_string ~part_01 ~part_02
;;
