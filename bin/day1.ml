open Core

let x, y =
  let ordered =
    In_channel.read_lines "./inputs/day1.txt"
    |> List.map ~f:Int.of_string
    |> List.sort ~compare:Int.compare
    |> List.fold ~init:[] ~f:(fun l e ->
      match l with
      | (e', y) :: l when e' = e -> (e', y + 1) :: l
      | l -> (e, 1) :: l)
    |> List.sort ~compare:(fun (_, y1) (_, y2) -> Int.compare y2 y1)
    |> List.map ~f:(fun (x, _) -> x)
  in
  ( ordered |> Fn.flip List.take 3 |> List.fold ~init:1 ~f:Int.( * )
  , ordered |> List.rev |> Fn.flip List.take 3 |> List.fold ~init:1 ~f:Int.( * ) )
;;
