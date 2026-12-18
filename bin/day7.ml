open Core

type instruction =
  | At of string * int * int
  | From of string * string * int * int
  | Between of string * string * string

let instructions =
  In_channel.read_lines "./inputs/day7.txt"
  |> List.map ~f:(String.split_on_chars ~on:[ ' '; ',' ])
  |> List.map ~f:(fun l ->
    match l with
    | [ a; "is"; "at"; x; y ] -> At (a, Int.of_string x, Int.of_string y)
    | [ a; "is"; x; y; "from"; b ] -> From (a, b, Int.of_string x, Int.of_string y)
    | [ a; "is"; "between"; b; "and"; c ] -> Between (a, b, c)
    | _ -> failwith "bad")
;;

let get_or_create_var ctx env name =
  match Map.find !env name with
  | Some v -> v
  | None ->
    let v = Z3.Arithmetic.Real.mk_const_s ctx name in
    env := Map.add_exn !env ~key:name ~data:v;
    v
;;

let add_tracked
      (ctx : Z3.context)
      (solver : Z3.Solver.solver)
      (tracker_map : string String.Map.t ref)
      ~(id : string)
      ~(label : string)
      (formula : Z3.Expr.expr)
  : unit
  =
  let track_var = Z3.Boolean.mk_const_s ctx id in
  tracker_map := Map.set !tracker_map ~key:id ~data:label;
  Z3.Solver.assert_and_track solver formula track_var
;;

let print_unsat_core (solver : Z3.Solver.solver) (tracker_map : string String.Map.t)
  : unit
  =
  let core = Z3.Solver.get_unsat_core solver in
  printf "UNSAT core (%d tracked item(s)):\n" (List.length core);
  List.iter core ~f:(fun expr ->
    let key = Z3.Expr.to_string expr in
    let label = Option.value (Map.find tracker_map key) ~default:key in
    printf "  - %s\n" label)
;;

let model, ctx, env =
  let ctx = Z3.mk_context [ "model", "true"; "unsat_core", "true" ] in
  let env = ref String.Map.empty in
  let trackers = ref String.Map.empty in
  let solver = Z3.Solver.mk_solver ctx None in
  instructions
  |> List.iteri ~f:(fun idx ins ->
    let base_id = sprintf "inst_%d" idx in
    match ins with
    | At (a, x, y) ->
      let a_x = get_or_create_var ctx env (a ^ "_x") in
      let a_y = get_or_create_var ctx env (a ^ "_y") in
      let eq_x = Z3.Boolean.mk_eq ctx a_x (Z3.Arithmetic.Real.mk_numeral_i ctx x) in
      let eq_y = Z3.Boolean.mk_eq ctx a_y (Z3.Arithmetic.Real.mk_numeral_i ctx y) in
      let label = sprintf "At (%s, %d, %d)" a x y in
      add_tracked ctx solver trackers ~id:(base_id ^ "_x") ~label eq_x;
      add_tracked ctx solver trackers ~id:(base_id ^ "_y") ~label eq_y
    | From (a, b, x, y) ->
      let a_x = get_or_create_var ctx env (a ^ "_x") in
      let a_y = get_or_create_var ctx env (a ^ "_y") in
      let b_x = get_or_create_var ctx env (b ^ "_x") in
      let b_y = get_or_create_var ctx env (b ^ "_y") in
      let b_x_diff =
        Z3.Arithmetic.mk_add ctx [ b_x; Z3.Arithmetic.Real.mk_numeral_i ctx x ]
      in
      let b_y_diff =
        Z3.Arithmetic.mk_add ctx [ b_y; Z3.Arithmetic.Real.mk_numeral_i ctx y ]
      in
      let eq_x = Z3.Boolean.mk_eq ctx a_x b_x_diff in
      let eq_y = Z3.Boolean.mk_eq ctx a_y b_y_diff in
      let label = sprintf "From (%s, %s, %d, %d)" a b x y in
      add_tracked ctx solver trackers ~id:(base_id ^ "_x") ~label eq_x;
      add_tracked ctx solver trackers ~id:(base_id ^ "_y") ~label eq_y
    | Between (a, b, c) ->
      let a_x = get_or_create_var ctx env (a ^ "_x") in
      let a_y = get_or_create_var ctx env (a ^ "_y") in
      let b_x = get_or_create_var ctx env (b ^ "_x") in
      let b_y = get_or_create_var ctx env (b ^ "_y") in
      let c_x = get_or_create_var ctx env (c ^ "_x") in
      let c_y = get_or_create_var ctx env (c ^ "_y") in
      let a_b_x_diff = Z3.Arithmetic.mk_sub ctx [ b_x; a_x ] in
      let a_b_y_diff = Z3.Arithmetic.mk_sub ctx [ b_y; a_y ] in
      let a_c_x_diff = Z3.Arithmetic.mk_sub ctx [ a_x; c_x ] in
      let a_c_y_diff = Z3.Arithmetic.mk_sub ctx [ a_y; c_y ] in
      let eq_x = Z3.Boolean.mk_eq ctx a_b_x_diff a_c_x_diff in
      let eq_y = Z3.Boolean.mk_eq ctx a_b_y_diff a_c_y_diff in
      let label = sprintf "Between (%s, %s, %s)" a b c in
      add_tracked ctx solver trackers ~id:(base_id ^ "_x") ~label eq_x;
      add_tracked ctx solver trackers ~id:(base_id ^ "_y") ~label eq_y);
  match Z3.Solver.check solver [] with
  | Z3.Solver.SATISFIABLE -> Z3.Solver.get_model solver, ctx, env
  | Z3.Solver.UNSATISFIABLE ->
    print_endline "UNSAT";
    print_unsat_core solver !trackers;
    None, ctx, env
  | Z3.Solver.UNKNOWN -> None, ctx, env
;;

let p1 =
  match model with
  | Some m ->
    (match
       ( Z3.Model.eval m (Map.find_exn !env "SHOVEL_x") true
       , Z3.Model.eval m (Map.find_exn !env "SHOVEL_y") true )
     with
     | Some x, Some y -> Z3.Expr.to_string x, Z3.Expr.to_string y
     | _ -> failwith "bad")
  | None -> failwith "bad"
;;

let p2 =
  match model with
  | Some m ->
    (match
       ( Z3.Model.eval m (Map.find_exn !env "X_x") true
       , Z3.Model.eval m (Map.find_exn !env "X_y") true )
     with
     | Some x, Some y -> Z3.Expr.to_string x, Z3.Expr.to_string y
     | _ -> failwith "bad")
  | None -> failwith "bad"
;;
