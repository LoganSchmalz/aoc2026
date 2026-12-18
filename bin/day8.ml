open Core

let pattern, start, length =
  match
    In_channel.read_lines "./inputs/day8.txt"
    |> List.map ~f:(fun s ->
      match String.split_on_chars s ~on:[ ' ' ] with
      | [ "Seed:"; p ] -> p
      | [ "Password"; "start:"; x ] -> x
      | [ "Password"; "length:"; n ] -> n
      | _ ->
        print_endline s;
        failwith "bad")
  with
  | [ pattern; start; length ] -> pattern, Int.of_string start, Int.of_string length
  | _ -> failwith "bad"
;;

let rec letter_at_i i =
  let len_orig = String.length pattern in
  if i <= len_orig
  then pattern.[i - 1]
  else (
    (* find which iteration n produced i *)
    (* len_orig + 1 + 2 + 3 + 4 + 5 + 6 + 7 + 8 + 9 + ... *)
    (* find n s.t. (i-len_orig) <= n*(n+1)/2 *)
    (* then 2*(i-len_orig) <= n*(n+1) *)
    (* then sqrt(2*(i-len_orig)) <= sqrt(n*(n+1)) < sqrt(n^2) *)
    let iteration =
      let res = Int.of_float_unchecked (sqrt (Float.of_int (2 * (i - len_orig)))) in
      if 2 * (i - len_orig) <= res * (res + 1) then res else res + 1
    in
    let len_gen = len_orig + (iteration * (iteration + 1) / 2) in
    let dist = len_gen - i in
    (* the distance the current index is from the end of the iteration is the same as the distance the copied index is from the its iteration *)
    (* so this is where we can recurse: the previous index is iteration + dist *)
    let prev_index = iteration + dist in
    letter_at_i prev_index)
;;

let p1 =
  String.of_list
    (List.map (List.init length ~f:(fun x -> x)) ~f:(fun x -> letter_at_i (x + start)))
;;

let p2 =
  String.of_list
    (List.map
       (List.init length ~f:(fun x -> x))
       ~f:(fun x -> letter_at_i (x + start + 100_000_000_000_000)))
;;
