open Core

type button =
  | Num of int
  | Mult of int
  | Div of int
  | Repl of int * int
  | Octal
  | Del

let buttons =
  In_channel.read_all "./inputs/day5.txt"
  |> String.split_on_chars ~on:[ ' '; '\n'; '['; ']' ]
  |> List.filter ~f:(fun s -> not (String.is_empty s))
  |> List.map ~f:(fun s ->
    match s with
    | "oct" -> Octal
    | "bksp" -> Del
    | _ ->
      (match s.[0] with
       | '*' -> Mult (Char.to_int s.[1] - 48)
       | '/' -> Div (Char.to_int s.[1] - 48)
       | _ ->
         if String.length s = 4
         then Repl (Char.to_int s.[0] - 48, Char.to_int s.[3] - 48)
         else Num (Char.to_int s.[0] - 48)))
;;

let state_transition v b =
  let v' =
    match b with
    | Num x -> (v * 10) + x
    | Mult x -> v * x
    | Div x -> v / x
    | Repl (x, y) ->
      Int.of_string
        (String.substr_replace_all
           (Int.to_string v)
           ~pattern:(Int.to_string x)
           ~with_:(Int.to_string y))
    | Octal ->
      let rec convert_oct x y place =
        let q, r = x / 8, x % 8 in
        if q = 0 then y + (r * place) else convert_oct q (y + (r * place)) (place * 10)
      in
      convert_oct v 0 1
    | Del -> v / 10
  in
  if v' <= 9999 then v' else v
;;

let nums1 = ref [ 0 ];;

for i = 1 to 3 do
  nums1
  := buttons
     |> List.map ~f:(fun b -> List.map !nums1 ~f:(fun v -> state_transition v b))
     |> Stdlib.List.flatten
     |> List.append !nums1
     |> Stdlib.List.sort_uniq Int.compare
done
;;

let p1 = List.fold !nums1 ~init:0 ~f:( + )
let nums2 = ref [ 0 ]

let p2 =
  let total = ref 0 in
  try
    while true do
      nums2
      := buttons
         |> List.map ~f:(fun b -> List.map !nums2 ~f:(fun v -> state_transition v b))
         |> Stdlib.List.flatten
         |> List.append !nums2
         |> Stdlib.List.sort_uniq Int.compare;
      let next = List.fold !nums2 ~init:0 ~f:( + ) in
      if next > !total then total := next else raise Exit
    done
  with
  | Exit -> !total
;;
