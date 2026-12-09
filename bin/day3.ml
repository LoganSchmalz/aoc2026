open Core

let find_rectangles l1 l2 =
  let c = List.zip_exn l1 l2 |> List.count ~f:(fun (t1, t2) -> t1 && t2) in
  c * (c - 1) / 2
;;

let coord_to_idx width (x, y) = x + (y * width)
let idx_to_coord width i = i % width, i / width

let list =
  In_channel.read_lines "./inputs/day3.txt"
  |> List.map ~f:String.to_list
  |> List.map
       ~f:
         (List.map ~f:(fun c ->
            match c with
            | '#' -> true
            | '.' -> false
            | _ -> failwith "bad"))
;;

let height, width = List.length list, List.length (List.hd_exn list)
let coord_to_idx, idx_to_coord = coord_to_idx width, idx_to_coord width

let map =
  let map = Int.Hash_set.create () in
  List.iteri list ~f:(fun y l ->
    List.iteri l ~f:(fun x l -> if l then Hash_set.add map (coord_to_idx (x, y))));
  map
;;

let p1 =
  let total = ref 0 in
  map
  |> Hash_set.iter ~f:(fun i ->
    let x, y = idx_to_coord i in
    for i = 1 to Int.min (width - x) (width - y) - 1 do
      if
        Hash_set.mem map (coord_to_idx (x + i, y))
        && Hash_set.mem map (coord_to_idx (x, y + i))
        && Hash_set.mem map (coord_to_idx (x + i, y + i))
      then total := !total + 1
    done);
  !total
;;

let p2 =
  let total = ref 0 in
  map
  |> Hash_set.iter ~f:(fun i ->
    let x, y = idx_to_coord i in
    for i = 1 to width - x - 1 do
      for j = 0 to Int.min x (width - y - i - 1) do
        if
          Hash_set.mem map (coord_to_idx (x + i, y + j))
          && Hash_set.mem map (coord_to_idx (x + i - j, y + j + i))
          && Hash_set.mem map (coord_to_idx (x - j, y + i))
        then total := !total + 1
      done
    done);
  !total
;;
