open Core

let () =
  print_endline
    (String.concat [ "Day1: "; Int.to_string Day1.x; ", "; Int.to_string Day1.y ]);
  print_endline
    (String.concat
       [ "Day2: "; Int.to_string (fst Day2.p1); ", "; Int.to_string (fst Day2.p2) ]);
  print_endline
    (String.concat [ "Day3: "; Int.to_string Day3.p1; ", "; Int.to_string Day3.p2 ]);
  print_endline
    (String.concat [ "Day4: "; Int.to_string Day4.p1; ", "; Int.to_string Day4.p2 ]);
  print_endline
    (String.concat [ "Day5: "; Int.to_string Day5.p1; ", "; Int.to_string Day5.p2 ]);
  print_endline
    (String.concat
       [ "Day6: "
       ; Int.to_string Day6.p1
       ; ", "
       ; "("
       ; Int.to_string (fst Day6.p2)
       ; ","
       ; Int.to_string (snd Day6.p2)
       ; ")"
       ]);
  print_endline
    (String.concat
       [ "Day7: "
       ; "("
       ; fst Day7.p1
       ; ","
       ; snd Day7.p1
       ; ")"
       ; ", "
       ; "("
       ; fst Day7.p2
       ; ","
       ; snd Day7.p2
       ; ")"
       ]);
  print_endline (String.concat [ "Day8: "; Day8.p1; ", "; Day8.p2 ])
;;
