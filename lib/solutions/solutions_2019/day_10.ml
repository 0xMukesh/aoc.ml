let solve ~input =
  let _ = Utils.read_lines ~path:input in
  Solution.make ~f:Int.to_string ~part_01:0 ~part_02:0
;;
