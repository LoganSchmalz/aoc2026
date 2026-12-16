open Core

let graph =
  let graph = Int.Table.create () in
  In_channel.read_lines "./inputs/day6.txt"
  |> List.map ~f:(fun s -> String.split_on_chars s ~on:[ '-'; ',' ])
  |> List.map ~f:(List.map ~f:Int.of_string)
  |> List.iter ~f:(fun l ->
    match l with
    | h :: t ->
      Hashtbl.set
        graph
        ~key:h
        ~data:
          (Set.union
             (Hashtbl.find_or_add graph h ~default:(fun _ -> Int.Set.empty))
             (Int.Set.of_list t));
      List.iter t ~f:(fun r ->
        Hashtbl.set
          graph
          ~key:r
          ~data:
            (Set.add (Hashtbl.find_or_add graph r ~default:(fun _ -> Int.Set.empty)) h))
    | _ -> failwith "bad");
  graph
;;

let print_graph graph =
  graph
  |> Hashtbl.iteri ~f:(fun ~key:k ~data:l ->
    print_endline
      (String.concat
         [ Int.to_string k
         ; "; "
         ; String.concat ~sep:", " (List.map (Set.to_list l) ~f:Int.to_string)
         ]))
;;

let corners = graph |> Hashtbl.filter ~f:(fun l -> Set.length l = 2) |> Hashtbl.keys
(* let test_print_corners = print_endline (String.concat ~sep:", " (List.map corners ~f:Int.to_string)) *)

(* Then because the structure is enforced as a square, fully connected grid,
   we can simply pick two corners and iterate down the diagonals by looking for shared connections,
   until we get to the same point *)
let p1 =
  match corners with
  | [ c1; c2; _; _ ] ->
    let c1 = ref c1 in
    let c2 = ref c2 in
    let last1 = ref 0 in
    let last2 = ref 0 in
    let last3 = ref 0 in
    let last4 = ref 0 in
    while !c1 <> !c2 do
      let next1 =
        Set.to_list (Set.remove (Set.remove (Hashtbl.find_exn graph !c1) !last1) !last2)
      in
      (match next1 with
       | [ l1; l2 ] ->
         last1 := l1;
         last2 := l2;
         c1
         := (match
               Set.to_list
                 (Set.remove
                    (Set.inter (Hashtbl.find_exn graph l1) (Hashtbl.find_exn graph l2))
                    !c1)
             with
              | [ next ] -> next
              | _ -> failwith "bad")
       | _ -> failwith "bad");
      let next2 =
        Set.to_list (Set.remove (Set.remove (Hashtbl.find_exn graph !c2) !last3) !last4)
      in
      match next2 with
      | [ l3; l4 ] ->
        last3 := l3;
        last4 := l4;
        c2
        := (match
              Set.to_list
                (Set.remove
                   (Set.inter (Hashtbl.find_exn graph l3) (Hashtbl.find_exn graph l4))
                   !c2)
            with
             | [ next ] -> next
             | _ -> failwith "bad")
      | _ -> failwith "bad"
    done;
    !c1
  | _ -> failwith "bad"
;;

let num_nodes = List.length (Hashtbl.keys graph)
let width = Int.of_float_unchecked (Float.sqrt (Float.of_int num_nodes))

let print_set set =
  print_endline (String.concat ~sep:", " (List.map (Set.to_list set) ~f:Int.to_string))
;;

let print_node graph n =
  print_string (Int.to_string n);
  print_string ": ";
  print_set (Hashtbl.find_exn graph n)
;;

let grid, one, two, three =
  match corners with
  | [ c; _; _; _ ] ->
    let grid = Array.make_matrix ~dimx:41 ~dimy:41 0 in
    let one = ref (-1, -1) in
    let two = ref (-1, -1) in
    let three = ref (-1, -1) in
    Array.set grid.(0) 0 c;
    (match c with
     | 1 -> one := 0, 0
     | 2 -> two := 0, 0
     | 3 -> three := 0, 0
     | _ -> ());
    for i = 0 to width - 1 do
      if i = 0
      then
        for j = 1 to width - 1 do
          let next_set = Hashtbl.find_exn graph grid.(i).(j - 1) in
          let next_set =
            if j >= 2 then Set.remove next_set grid.(i).(j - 2) else next_set
          in
          let next_node =
            Set.find_exn next_set ~f:(fun n -> Set.length (Hashtbl.find_exn graph n) <= 3)
          in
          Array.set grid.(i) j next_node;
          match next_node with
          | 1 -> one := i, j
          | 2 -> two := i, j
          | 3 -> three := i, j
          | _ -> ()
        done
      else (
        let next_set = Hashtbl.find_exn graph grid.(i - 1).(0) in
        let next_set = Set.remove next_set grid.(i - 1).(1) in
        let next_set =
          if i >= 2 then Set.remove next_set grid.(i - 2).(0) else next_set
        in
        let next_node =
          Set.find_exn next_set ~f:(fun n -> Set.length (Hashtbl.find_exn graph n) <= 3)
        in
        Array.set grid.(i) 0 next_node;
        (match next_node with
         | 1 -> one := i, 0
         | 2 -> two := i, 0
         | 3 -> three := i, 0
         | _ -> ());
        for j = 1 to width - 1 do
          let next_set = Hashtbl.find_exn graph grid.(i).(j - 1) in
          let next_set =
            if i >= 1 then Set.remove next_set grid.(i - 1).(j - 1) else next_set
          in
          let next_set = Set.inter next_set (Hashtbl.find_exn graph grid.(i - 1).(j)) in
          let next_node = Set.choose_exn next_set in
          Array.set grid.(i) j next_node;
          match next_node with
          | 1 -> one := i, j
          | 2 -> two := i, j
          | 3 -> three := i, j
          | _ -> ()
        done)
    done;
    grid, !one, !two, !three
  | _ -> failwith "bad"
;;

let grid_find grid n =
  let x, y = ref (-1), ref (-1) in
  (try
     for i = 0 to Array.length grid - 1 do
       for j = 0 to Array.length grid.(0) - 1 do
         if grid.(i).(j) = n
         then (
           x := i;
           y := j;
           raise Exit)
         else ()
       done
     done
   with
   | Exit -> ());
  match !x, !y with
  | -1, _ | _, -1 -> None
  | _, _ -> Some (!x, !y)
;;

let grid_find_exn grid n =
  let x, y = ref (-1), ref (-1) in
  (try
     for i = 0 to Array.length grid - 1 do
       for j = 0 to Array.length grid - 1 do
         if grid.(i).(j) = n
         then (
           x := i;
           y := j;
           raise Exit)
         else ()
       done
     done
   with
   | Exit -> ());
  match !x, !y with
  | -1, _ | _, -1 -> failwith "bad"
  | _, _ -> !x, !y
;;

let anchors =
  In_channel.read_lines "./inputs/day6p2.txt"
  |> List.map ~f:(fun s ->
    match List.map (String.split s ~on:',') ~f:Int.of_string with
    | [ x; y ] -> x, y
    | _ -> failwith "bad")
  |> List.to_array
;;

let unmodified = grid
let flipped_x = Array.map grid ~f:Array.rev
let flipped_y = Array.rev grid
let transpose = Array.transpose_exn grid
let antitranspose = Array.rev (Array.map (Array.transpose_exn grid) ~f:Array.rev)
let rotated90 = Array.map (Array.transpose_exn grid) ~f:Array.rev
let rotated180 = Array.rev flipped_x
let rotated270 = Array.transpose_exn (Array.map grid ~f:Array.rev)

let grids =
  [ unmodified
  ; flipped_x
  ; flipped_y
  ; transpose
  ; antitranspose
  ; rotated90
  ; rotated180
  ; rotated270
  ]
;;

let no_dup_check =
  if
    List.contains_dup grids ~compare:(fun a b ->
      Bool.to_int (not (Array.equal (Array.equal Int.equal) a b)))
  then failwith "bad"
;;

let matching_grid =
  List.find_exn grids ~f:(fun g ->
    let one = grid_find_exn g 1 in
    let two = grid_find_exn g 2 in
    if
      fst one - fst two = fst anchors.(0) - fst anchors.(1)
      && snd one - snd two = snd anchors.(0) - snd anchors.(1)
    then (
      let three = grid_find_exn g 3 in
      if
        fst one - fst three = fst anchors.(0) - fst anchors.(2)
        && snd one - snd three = snd anchors.(0) - snd anchors.(2)
        && fst two - fst three = fst anchors.(1) - fst anchors.(2)
        && snd two - snd three = snd anchors.(1) - snd anchors.(2)
      then true
      else false)
    else false)
;;

let p2 =
  let x, y = grid_find_exn matching_grid 1 in
  let offset_x, offset_y = fst anchors.(0) - x, snd anchors.(0) - y in
  let a, b = grid_find_exn matching_grid 2026 in
  a + offset_x, b + offset_y
;;

(* linear algebra solution below *)
let x2026, y2026 = grid_find_exn grid 2026

let (a, b, c), (d, e, f) =
  let augmented = Array.make_matrix ~dimx:3 ~dimy:5 1.0 in
  augmented.(0).(0) <- Float.of_int (fst one);
  augmented.(0).(1) <- Float.of_int (snd one);
  augmented.(1).(0) <- Float.of_int (fst two);
  augmented.(1).(1) <- Float.of_int (snd two);
  augmented.(2).(0) <- Float.of_int (fst three);
  augmented.(2).(1) <- Float.of_int (snd three);
  augmented.(0).(3) <- Float.of_int (fst anchors.(0));
  augmented.(0).(4) <- Float.of_int (snd anchors.(0));
  augmented.(1).(3) <- Float.of_int (fst anchors.(1));
  augmented.(1).(4) <- Float.of_int (snd anchors.(1));
  augmented.(2).(3) <- Float.of_int (fst anchors.(2));
  augmented.(2).(4) <- Float.of_int (snd anchors.(2));
  for col = 0 to 2 do
    let candidates =
      List.init (3 - col) ~f:(fun i ->
        let r = col + i in
        Float.abs augmented.(r).(col), r)
    in
    let pivot_row =
      match List.max_elt candidates ~compare:(fun (x, _) (y, _) -> Float.compare x y) with
      | Some (_, r) -> r
      | None -> failwith "bad"
    in
    if Float.(abs augmented.(pivot_row).(col) < 1e-9)
    then failwith "singular matrix"
    else (
      Array.swap augmented col pivot_row;
      let pivot_val = augmented.(col).(col) in
      Array.map_inplace augmented.(col) ~f:(fun x -> x /. pivot_val);
      for row = 0 to 2 do
        if row <> col
        then (
          let factor = augmented.(row).(col) in
          augmented.(row)
          <- Array.mapi augmented.(row) ~f:(fun i v ->
               v -. (factor *. augmented.(col).(i))))
      done)
  done;
  ( ( Float.iround_nearest_exn augmented.(0).(3)
    , Float.iround_nearest_exn augmented.(1).(3)
    , Float.iround_nearest_exn augmented.(2).(3) )
  , ( Float.iround_nearest_exn augmented.(0).(4)
    , Float.iround_nearest_exn augmented.(1).(4)
    , Float.iround_nearest_exn augmented.(2).(4) ) )
;;

let p2_linalg = (a * x2026) + (b * y2026) + c, (d * x2026) + (e * y2026) + f
