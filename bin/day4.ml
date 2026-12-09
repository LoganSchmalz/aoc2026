open Core

let list = In_channel.read_lines "./inputs/day4.txt"

let find_min s =
  let matched = ref s in
  (try
     for i = 1 to String.length s - 1 do
       let matcher_string = String.slice s 0 i in
       let matches = ref true in
       (try
          for j = i to String.length s - 1 do
            match matcher_string.[j % String.length matcher_string], s.[j] with
            | '?', _ | _, '?' ->
              for k = j / String.length matcher_string downto 1 do
                if
                  not
                    Char.(
                      s.[j - (String.length matcher_string * k)] = s.[j]
                      || s.[j - (String.length matcher_string * k)] = '?'
                      || s.[j] = '?')
                then raise Exit
              done
            | a, b -> if not Char.(a = b) then raise Exit
          done
        with
        | Exit -> matches := false);
       if !matches
       then (
         matched := matcher_string;
         raise Exit)
     done
   with
   | Exit -> ());
  !matched
;;

let p1 =
  list |> List.map ~f:find_min |> List.map ~f:String.length |> List.fold ~init:0 ~f:( + )
;;

let p2 = list |> List.fold ~init:"" ~f:String.append |> find_min |> String.length
