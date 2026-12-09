open Core

let p1, p2 =
  let steps =
    In_channel.read_all "./inputs/day2.txt"
    |> String.to_list
    |> List.filter ~f:(fun c ->
      Char.(c = 'r' || c = 'o' || c = 'y' || c = 'g' || c = 'b' || c = 'v'))
    |> List.map ~f:(fun c ->
      match c with
      | 'r' -> 6 (*special case*)
      | 'o' -> 1
      | 'y' -> 2
      | 'g' -> 3
      | 'b' -> 4
      | 'v' -> 5
      | _ -> failwith "bad")
  in
  ( steps
    |> List.fold ~init:(0, 0) ~f:(fun (total_dist, curr) a ->
      let dist_travelled = (a - curr) % 6 in
      if dist_travelled = 0 then total_dist + 6, a else total_dist + dist_travelled, a)
  , steps
    |> List.sort ~compare:(Fn.flip Int.compare)
    |> List.fold ~init:(0, 0) ~f:(fun (total_dist, curr) a ->
      let dist_travelled = (a - curr) % 6 in
      if dist_travelled = 0 then total_dist + 6, a else total_dist + dist_travelled, a) )
;;
