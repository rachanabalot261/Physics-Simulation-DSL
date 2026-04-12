open OUnit2
open My_dsl.Checker
open My_dsl.Ast

(* -------------------------------------------------- *)
(* Test Utilities                                     *)
(* -------------------------------------------------- *)

(* Run analyse and return (errors, warnings) *)
let check prog = analyse prog

(* True if analyse returns no errors *)
let passes prog = fst (check prog) = []

(* True if analyse returns at least one error whose message contains substr *)
let has_error substr prog =
  List.exists
    (fun d ->
      let s = d.msg in
      let n = String.length substr and m = String.length s in
      let rec loop i =
        if i > m - n then false
        else if String.sub s i n = substr then true
        else loop (i + 1)
      in
      loop 0)
    (fst (check prog))

(* True if analyse returns at least one warning whose message contains substr *)
let has_warn substr prog =
  List.exists
    (fun d ->
      let s = d.msg in
      let n = String.length substr and m = String.length s in
      let rec loop i =
        if i > m - n then false
        else if String.sub s i n = substr then true
        else loop (i + 1)
      in
      loop 0)
    (snd (check prog))

(* Minimal valid static body for reuse *)
let floor_body =
  {
    name = "floor";
    body_type = Static;
    mass = None;
    pos = Tuple (Float 0.0, Float 0.0);
    vel = None;
    shape = Rectangle (Float 100.0, Float 10.0);
    restitution = Float 0.5;
    tags = [];
    properties = [];
  }

(* Minimal valid dynamic body for reuse *)
let ball_body =
  {
    name = "ball";
    body_type = Dynamic;
    mass = Some (Float 1.0);
    pos = Tuple (Float 0.0, Float 10.0);
    vel = Some (Tuple (Float 0.0, Float 0.0));
    shape = Circle (Float 5.0);
    restitution = Float 0.8;
    tags = [];
    properties = [];
  }

(* Minimal valid gravity force *)
let gravity_force =
  {
    lambda =
      Lambda
        ( "b",
          "time",
          Tuple
            ( Float 0.0,
              Unary (Neg, Binary (Float 9.8, Mul, BodyField (Ident "b", Mass)))
            ) );
    targets = None;
    target_tags = None;
  }

(* Minimal valid program with one body and one force *)
let minimal_prog bodies forces globals run_body =
  {
    window = { width = Float 800.0; height = Float 600.0 };
    globals;
    bodies;
    forces;
    run = { steps = Float 100.0; dt = Float 0.016; body = run_body };
  }

(* -------------------------------------------------- *)
(* 1. Window checks                                   *)
(* -------------------------------------------------- *)

let test_window_ok _ =
  let prog = minimal_prog [ floor_body ] [] [] [] in
  assert (not (has_error "window" prog))

let test_window_zero_width _ =
  let prog =
    {
      (minimal_prog [ floor_body ] [] [] []) with
      window = { width = Float 0.0; height = Float 600.0 };
    }
  in
  assert (has_error "width" prog)

let test_window_negative_height _ =
  let prog =
    {
      (minimal_prog [ floor_body ] [] [] []) with
      window = { width = Float 800.0; height = Float (-1.0) };
    }
  in
  assert (has_error "height" prog)

(* clean: positive window dimensions produce no window errors *)
let test_window_positive_passes _ =
  let prog =
    {
      (minimal_prog [ floor_body ] [] [] []) with
      window = { width = Float 1920.0; height = Float 1080.0 };
    }
  in
  assert (not (has_error "window" prog))

(* -------------------------------------------------- *)
(* 2. Empty program / no forces warnings              *)
(* -------------------------------------------------- *)

let test_no_bodies_warns _ =
  let prog = minimal_prog [] [] [] [] in
  assert (has_warn "no bodies" prog)

let test_no_forces_warns _ =
  let prog = minimal_prog [ floor_body ] [] [] [] in
  assert (has_warn "no forces" prog)

let test_with_bodies_and_forces_no_warn _ =
  let prog = minimal_prog [ ball_body ] [ gravity_force ] [] [] in
  assert (not (has_warn "no bodies" prog));
  assert (not (has_warn "no forces" prog))

(* clean: valid program with body and force passes entirely *)
let test_valid_program_passes _ =
  let prog = minimal_prog [ ball_body ] [ gravity_force ] [] [] in
  assert (passes prog)

(* -------------------------------------------------- *)
(* 3. Duplicate body names                            *)
(* -------------------------------------------------- *)

let test_duplicate_body_error _ =
  let b2 = { ball_body with name = "ball" } in
  let prog = minimal_prog [ ball_body; b2 ] [ gravity_force ] [] [] in
  assert (has_error "Duplicate body" prog)

let test_unique_body_names_ok _ =
  let b2 = { floor_body with name = "wall" } in
  let prog = minimal_prog [ ball_body; b2 ] [ gravity_force ] [] [] in
  assert (not (has_error "Duplicate body" prog))

(* clean: two differently named bodies produce no errors *)
let test_two_distinct_bodies_passes _ =
  let b2 = { floor_body with name = "ground" } in
  let prog = minimal_prog [ ball_body; b2 ] [ gravity_force ] [] [] in
  assert (not (has_error "Duplicate body" prog));
  assert (not (has_error "reserved keyword" prog))

(* -------------------------------------------------- *)
(* 4. Reserved keyword body names                     *)
(* -------------------------------------------------- *)

let test_reserved_body_name_error _ =
  let bad = { ball_body with name = "if" } in
  let prog = minimal_prog [ bad ] [ gravity_force ] [] [] in
  assert (has_error "reserved keyword" prog)

let test_valid_body_name_ok _ =
  let prog = minimal_prog [ ball_body ] [ gravity_force ] [] [] in
  assert (not (has_error "reserved keyword" prog))

(* clean: body name that merely starts with a keyword prefix is fine *)
let test_body_name_keyword_prefix_ok _ =
  let b = { ball_body with name = "planet" } in
  let prog = minimal_prog [ b ] [ gravity_force ] [] [] in
  assert (not (has_error "reserved keyword" prog))

(* -------------------------------------------------- *)
(* 5. Body mass checks                                *)
(* -------------------------------------------------- *)

let test_dynamic_no_mass_warns _ =
  let b = { ball_body with mass = None } in
  let prog = minimal_prog [ b ] [ gravity_force ] [] [] in
  assert (has_warn "dynamic body has no mass" prog)

let test_static_with_mass_warns _ =
  let b = { floor_body with mass = Some (Float 5.0) } in
  let prog = minimal_prog [ b ] [] [] [] in
  assert (has_warn "static body mass is ignored" prog)

let test_negative_mass_error _ =
  let b = { ball_body with mass = Some (Float (-1.0)) } in
  let prog = minimal_prog [ b ] [ gravity_force ] [] [] in
  assert (has_error "mass must be positive" prog)

let test_zero_mass_error _ =
  let b = { ball_body with mass = Some (Float 0.0) } in
  let prog = minimal_prog [ b ] [ gravity_force ] [] [] in
  assert (has_error "mass must be positive" prog)

(* clean: dynamic body with positive mass produces no mass errors *)
let test_positive_mass_passes _ =
  let b = { ball_body with mass = Some (Float 5.0) } in
  let prog = minimal_prog [ b ] [ gravity_force ] [] [] in
  assert (not (has_error "mass" prog))

(* clean: static body with no mass produces no mass errors *)
let test_static_no_mass_passes _ =
  let prog = minimal_prog [ floor_body ] [] [] [] in
  assert (not (has_error "mass" prog))

(* -------------------------------------------------- *)
(* 6. Body position / velocity vector checks          *)
(* -------------------------------------------------- *)

let test_pos_not_tuple_error _ =
  let b = { ball_body with pos = Float 5.0 } in
  let prog = minimal_prog [ b ] [ gravity_force ] [] [] in
  assert (has_error "pos must be a vector" prog)

let test_vel_not_tuple_error _ =
  let b = { ball_body with vel = Some (Float 5.0) } in
  let prog = minimal_prog [ b ] [ gravity_force ] [] [] in
  assert (has_error "vel must be a vector" prog)

let test_pos_tuple_ok _ =
  let prog = minimal_prog [ ball_body ] [ gravity_force ] [] [] in
  assert (not (has_error "pos must be a vector" prog))

(* clean: valid pos and vel produce no vector errors *)
let test_valid_vectors_passes _ =
  let b =
    {
      ball_body with
      pos = Tuple (Float 100.0, Float 200.0);
      vel = Some (Tuple (Float 1.0, Float (-1.0)));
    }
  in
  let prog = minimal_prog [ b ] [ gravity_force ] [] [] in
  assert (not (has_error "must be a vector" prog))

(* -------------------------------------------------- *)
(* 7. Shape dimension checks                          *)
(* -------------------------------------------------- *)

let test_circle_negative_radius_error _ =
  let b = { ball_body with shape = Circle (Float (-3.0)) } in
  let prog = minimal_prog [ b ] [ gravity_force ] [] [] in
  assert (has_error "radius must be positive" prog)

let test_rect_zero_width_error _ =
  let b = { floor_body with shape = Rectangle (Float 0.0, Float 10.0) } in
  let prog = minimal_prog [ b ] [] [] [] in
  assert (has_error "width must be positive" prog)

let test_rect_negative_height_error _ =
  let b = { floor_body with shape = Rectangle (Float 10.0, Float (-5.0)) } in
  let prog = minimal_prog [ b ] [] [] [] in
  assert (has_error "height must be positive" prog)

(* clean: valid circle radius produces no shape errors *)
let test_valid_circle_passes _ =
  let b = { ball_body with shape = Circle (Float 10.0) } in
  let prog = minimal_prog [ b ] [ gravity_force ] [] [] in
  assert (not (has_error "radius" prog))

(* clean: valid rectangle dimensions produce no shape errors *)
let test_valid_rect_passes _ =
  let b = { floor_body with shape = Rectangle (Float 50.0, Float 20.0) } in
  let prog = minimal_prog [ b ] [] [] [] in
  assert (not (has_error "width" prog));
  assert (not (has_error "height" prog))

(* -------------------------------------------------- *)
(* 8. Body field access checks                        *)
(* -------------------------------------------------- *)

let test_radius_on_rect_error _ =
  let prog =
    minimal_prog [ floor_body ] [] []
      [ Assign ("r", BodyField (Ident "floor", Radius)) ]
  in
  assert (has_error "radius not allowed for rectangle" prog)

let test_width_on_circle_error _ =
  let prog =
    minimal_prog [ ball_body ] [ gravity_force ] []
      [ Assign ("w", BodyField (Ident "ball", Width)) ]
  in
  assert (has_error "width/height not allowed for circle" prog)

let test_force_on_static_error _ =
  let prog =
    minimal_prog [ floor_body ] [] []
      [ Assign ("f", BodyField (Ident "floor", Force)) ]
  in
  assert (has_error "force/acceleration only allowed for dynamic bodies" prog)

let test_pos_on_dynamic_ok _ =
  let prog =
    minimal_prog [ ball_body ] [ gravity_force ] []
      [ Assign ("p", BodyField (Ident "ball", Pos)) ]
  in
  assert (not (has_error "Body 'ball'" prog))

(* clean: radius on circle body produces no field access error *)
let test_radius_on_circle_passes _ =
  let prog =
    minimal_prog [ ball_body ] [ gravity_force ] []
      [ Assign ("r", BodyField (Ident "ball", Radius)) ]
  in
  assert (not (has_error "radius" prog))

(* clean: width on rect body produces no field access error *)
let test_width_on_rect_passes _ =
  let prog =
    minimal_prog [ floor_body ] [] []
      [ Assign ("w", BodyField (Ident "floor", Width)) ]
  in
  assert (not (has_error "width" prog))

(* clean: force on dynamic body produces no field access error *)
let test_force_on_dynamic_passes _ =
  let prog =
    minimal_prog [ ball_body ] [ gravity_force ] []
      [ Assign ("f", BodyField (Ident "ball", Force)) ]
  in
  assert (not (has_error "force/acceleration" prog))

(* -------------------------------------------------- *)
(* 9. Restitution checks                              *)
(* -------------------------------------------------- *)

let test_restitution_above_one_error _ =
  let b = { ball_body with restitution = Float 1.5 } in
  let prog = minimal_prog [ b ] [ gravity_force ] [] [] in
  assert (has_error "restitution must be between 0 and 1" prog)

let test_restitution_negative_error _ =
  let b = { ball_body with restitution = Float (-0.1) } in
  let prog = minimal_prog [ b ] [ gravity_force ] [] [] in
  assert (has_error "restitution must be between 0 and 1" prog)

let test_restitution_zero_ok _ =
  let b = { ball_body with restitution = Float 0.0 } in
  let prog = minimal_prog [ b ] [ gravity_force ] [] [] in
  assert (not (has_error "restitution" prog))

let test_restitution_one_ok _ =
  let b = { ball_body with restitution = Float 1.0 } in
  let prog = minimal_prog [ b ] [ gravity_force ] [] [] in
  assert (not (has_error "restitution" prog))

(* clean: mid-range restitution produces no errors *)
let test_restitution_mid_passes _ =
  let b = { ball_body with restitution = Float 0.5 } in
  let prog = minimal_prog [ b ] [ gravity_force ] [] [] in
  assert (not (has_error "restitution" prog))

(* -------------------------------------------------- *)
(* 10. Force target checks                            *)
(* -------------------------------------------------- *)

let test_force_unknown_target_error _ =
  let f = { gravity_force with targets = Some [ "ghost" ] } in
  let prog = minimal_prog [ ball_body ] [ f ] [] [] in
  assert (has_error "not a declared body" prog)

let test_force_known_target_ok _ =
  let f = { gravity_force with targets = Some [ "ball" ] } in
  let prog = minimal_prog [ ball_body ] [ f ] [] [] in
  assert (not (has_error "not a declared body" prog))

let test_force_no_target_ok _ =
  let prog = minimal_prog [ ball_body ] [ gravity_force ] [] [] in
  assert (not (has_error "not a declared body" prog))

(* clean: force targeting one of two bodies produces no target errors *)
let test_force_targets_one_of_two_passes _ =
  let b2 = { floor_body with name = "ground" } in
  let f = { gravity_force with targets = Some [ "ball" ] } in
  let prog = minimal_prog [ ball_body; b2 ] [ f ] [] [] in
  assert (not (has_error "not a declared body" prog))

(* -------------------------------------------------- *)
(* 11. Force lambda type checks                       *)
(* -------------------------------------------------- *)

let test_force_returns_num_error _ =
  let f = { gravity_force with lambda = Lambda ("b", "time", Float 9.8) } in
  let prog = minimal_prog [ ball_body ] [ f ] [] [] in
  assert (has_error "must return (num, num)" prog)

let test_force_returns_tuple_ok _ =
  let prog = minimal_prog [ ball_body ] [ gravity_force ] [] [] in
  assert (not (has_error "must return" prog))

let test_force_not_lambda_error _ =
  let f = { gravity_force with lambda = Float 0.0 } in
  let prog = minimal_prog [ ball_body ] [ f ] [] [] in
  assert (has_error "expected lambda" prog)

(* clean: constant tuple force produces no lambda errors *)
let test_force_constant_tuple_passes _ =
  let f =
    {
      gravity_force with
      lambda = Lambda ("b", "time", Tuple (Float 0.0, Float (-9.8)));
    }
  in
  let prog = minimal_prog [ ball_body ] [ f ] [] [] in
  assert (not (has_error "must return" prog));
  assert (not (has_error "expected lambda" prog))

(* -------------------------------------------------- *)
(* 12. Run block — assignment type errors             *)
(* -------------------------------------------------- *)

let test_run_assign_type_error _ =
  let prog =
    minimal_prog [ ball_body ] [ gravity_force ] []
      [ Assign ("x", Binary (Bool true, Add, Float 1.0)) ]
  in
  assert (has_error "type error in assignment" prog)

let test_run_assign_ok _ =
  let prog =
    minimal_prog [ ball_body ] [ gravity_force ] []
      [ Assign ("x", Binary (Float 1.0, Add, Float 2.0)) ]
  in
  assert (not (has_error "type error in assignment" prog))

let test_run_assign_reserved_name_error _ =
  let prog =
    minimal_prog [ ball_body ] [ gravity_force ] [] [ Assign ("if", Float 1.0) ]
  in
  assert (has_error "reserved keyword" prog)

(* clean: assigning a tuple expression produces no type errors *)
let test_run_assign_tuple_passes _ =
  let prog =
    minimal_prog [ ball_body ] [ gravity_force ] []
      [ Assign ("v", Tuple (Float 1.0, Float 2.0)) ]
  in
  assert (not (has_error "type error in assignment" prog))

(* -------------------------------------------------- *)
(* 13. Run block — if condition checks                *)
(* -------------------------------------------------- *)

let test_run_if_non_bool_cond_error _ =
  let prog =
    minimal_prog [ ball_body ] [ gravity_force ] []
      [ If (Float 1.0, [ Assign ("x", Float 0.0) ], None) ]
  in
  assert (has_error "if condition must be boolean" prog)

let test_run_if_float_literal_warns _ =
  let prog =
    minimal_prog [ ball_body ] [ gravity_force ] []
      [ If (Float 1.0, [ Assign ("x", Float 0.0) ], None) ]
  in
  assert (has_warn "if-condition is a float literal" prog)

let test_run_if_bool_cond_ok _ =
  let prog =
    minimal_prog [ ball_body ] [ gravity_force ] []
      [
        If (Binary (Float 1.0, Gt, Float 0.0), [ Assign ("x", Float 1.0) ], None);
      ]
  in
  assert (not (has_error "if condition must be boolean" prog))

(* clean: if with else block and bool condition produces no errors *)
let test_run_if_else_passes _ =
  let cond = Binary (Float 2.0, Gt, Float 1.0) in
  let prog =
    minimal_prog [ ball_body ] [ gravity_force ] []
      [
        If (cond, [ Assign ("x", Float 1.0) ], Some [ Assign ("x", Float 0.0) ]);
      ]
  in
  assert (not (has_error "if condition" prog))

(* -------------------------------------------------- *)
(* 14. Run block — undefined identifier               *)
(* -------------------------------------------------- *)

let test_run_undef_ident_error _ =
  let prog =
    minimal_prog [ ball_body ] [ gravity_force ] []
      [ Assign ("x", Ident "ghost_var") ]
  in
  assert (has_error "used before it was declared" prog)

let test_run_body_ident_ok _ =
  let prog =
    minimal_prog [ ball_body ] [ gravity_force ] []
      [ Assign ("p", BodyField (Ident "ball", Pos)) ]
  in
  assert (not (has_error "used before it was declared" prog))

let test_run_global_in_scope _ =
  let prog =
    minimal_prog [ ball_body ] [ gravity_force ]
      [ Assign ("g", Float 9.8) ]
      [ Assign ("x", Binary (Ident "g", Mul, Float 2.0)) ]
  in
  assert (not (has_error "used before it was declared" prog))

(* clean: previously assigned run var is in scope for the next stmt *)
let test_run_sequential_assign_passes _ =
  let prog =
    minimal_prog [ ball_body ] [ gravity_force ] []
      [
        Assign ("a", Float 1.0); Assign ("b", Binary (Ident "a", Mul, Float 2.0));
      ]
  in
  assert (not (has_error "used before it was declared" prog))

(* -------------------------------------------------- *)
(* 15. Run block — impulse type check                 *)
(* -------------------------------------------------- *)

let test_impulse_non_tuple_error _ =
  let prog =
    minimal_prog [ ball_body ] [ gravity_force ] []
      [ Impulse (Ident "ball", Float 5.0) ]
  in
  assert (has_error "impulse vector must be a tuple" prog)

let test_impulse_tuple_ok _ =
  let prog =
    minimal_prog [ ball_body ] [ gravity_force ] []
      [ Impulse (Ident "ball", Tuple (Float 0.0, Float 10.0)) ]
  in
  assert (not (has_error "impulse vector" prog))

(* clean: impulse with a scalar-times-tuple expression passes *)
let test_impulse_expr_tuple_passes _ =
  let vec = Binary (Tuple (Float 0.0, Float 1.0), Mul, Float 5.0) in
  let prog =
    minimal_prog [ ball_body ] [ gravity_force ] []
      [ Impulse (Ident "ball", vec) ]
  in
  assert (not (has_error "impulse vector" prog))

(* -------------------------------------------------- *)
(* 16. Division by zero                               *)
(* -------------------------------------------------- *)

let test_div_zero_error _ =
  let prog =
    minimal_prog [ ball_body ] [ gravity_force ] []
      [ Assign ("x", Binary (Float 1.0, Div, Float 0.0)) ]
  in
  assert (has_error "Division by zero" prog)

let test_div_nonzero_ok _ =
  let prog =
    minimal_prog [ ball_body ] [ gravity_force ] []
      [ Assign ("x", Binary (Float 1.0, Div, Float 2.0)) ]
  in
  assert (not (has_error "Division by zero" prog))

(* clean: division by a variable does not trigger div-zero error *)
let test_div_by_var_passes _ =
  let prog =
    minimal_prog [ ball_body ] [ gravity_force ]
      [ Assign ("d", Float 3.0) ]
      [ Assign ("x", Binary (Float 6.0, Div, Ident "d")) ]
  in
  assert (not (has_error "Division by zero" prog))

(* -------------------------------------------------- *)
(* 17. Global reserved keyword check                  *)
(* -------------------------------------------------- *)

let test_global_reserved_error _ =
  let prog =
    minimal_prog [ ball_body ] [ gravity_force ]
      [ Assign ("print", Float 1.0) ]
      []
  in
  assert (has_error "reserved keyword" prog)

let test_global_valid_ok _ =
  let prog =
    minimal_prog [ ball_body ] [ gravity_force ]
      [ Assign ("gravity", Float 9.8) ]
      []
  in
  assert (not (has_error "reserved keyword" prog))

(* clean: multiple valid globals produce no reserved keyword errors *)
let test_multiple_globals_pass _ =
  let prog =
    minimal_prog [ ball_body ] [ gravity_force ]
      [
        Assign ("gravity", Float 9.8);
        Assign ("scale", Float 2.0);
        Assign ("drag", Float 0.01);
      ]
      []
  in
  assert (not (has_error "reserved keyword" prog))

(* -------------------------------------------------- *)
(* 18. Global type mismatch                           *)
(* -------------------------------------------------- *)

let test_global_type_mismatch_error _ =
  let prog =
    minimal_prog [ ball_body ] [ gravity_force ]
      [ Assign ("g", Binary (Bool true, Add, Float 1.0)) ]
      []
  in
  assert (has_error "type mismatch" prog)

let test_global_valid_num_ok _ =
  let prog =
    minimal_prog [ ball_body ] [ gravity_force ] [ Assign ("g", Float 9.8) ] []
  in
  assert (not (has_error "type mismatch" prog))

(* clean: global assigned a well-typed tuple expression produces no error *)
let test_global_tuple_passes _ =
  let prog =
    minimal_prog [ ball_body ] [ gravity_force ]
      [ Assign ("origin", Tuple (Float 0.0, Float 0.0)) ]
      []
  in
  assert (not (has_error "type mismatch" prog))

(* -------------------------------------------------- *)
(* 19. Run param checks                               *)
(* -------------------------------------------------- *)

let test_run_zero_steps_error _ =
  let prog =
    {
      (minimal_prog [ ball_body ] [ gravity_force ] [] []) with
      run = { steps = Float 0.0; dt = Float 0.016; body = [] };
    }
  in
  assert (has_error "steps" prog)

let test_run_negative_dt_error _ =
  let prog =
    {
      (minimal_prog [ ball_body ] [ gravity_force ] [] []) with
      run = { steps = Float 100.0; dt = Float (-0.016); body = [] };
    }
  in
  assert (has_error "dt" prog)

let test_run_valid_params_ok _ =
  let prog = minimal_prog [ ball_body ] [ gravity_force ] [] [] in
  assert (not (has_error "steps" prog));
  assert (not (has_error "dt" prog))

(* clean: large steps and small dt produce no run param errors *)
let test_run_large_steps_passes _ =
  let prog =
    {
      (minimal_prog [ ball_body ] [ gravity_force ] [] []) with
      run = { steps = Float 10000.0; dt = Float 0.001; body = [] };
    }
  in
  assert (not (has_error "steps" prog));
  assert (not (has_error "dt" prog))

(* -------------------------------------------------- *)
(* 20. ForEach condition type check                   *)
(* -------------------------------------------------- *)

let test_foreach_non_bool_cond_error _ =
  let prog =
    minimal_prog [ ball_body ] [ gravity_force ] []
      [ ForEach ("b", Some (Float 1.0), [ Assign ("x", Float 0.0) ]) ]
  in
  assert (has_error "condition must be boolean" prog)

let test_foreach_bool_cond_ok _ =
  let prog =
    minimal_prog [ ball_body ] [ gravity_force ] []
      [
        ForEach
          ( "b",
            Some (Binary (Float 1.0, Gt, Float 0.0)),
            [ Assign ("x", Float 1.0) ] );
      ]
  in
  assert (not (has_error "condition must be boolean" prog))

(* clean: foreach with no condition produces no errors *)
let test_foreach_no_cond_passes _ =
  let prog =
    minimal_prog [ ball_body ] [ gravity_force ] []
      [ ForEach ("b", None, [ Assign ("x", Float 0.0) ]) ]
  in
  assert (not (has_error "condition must be boolean" prog))

(* clean: foreach condition using body field comparison passes *)
let test_foreach_body_field_cond_passes _ =
  let cond =
    Binary (Component (BodyField (Ident "b", Pos), Y), Gt, Float 0.0)
  in
  let prog =
    minimal_prog [ ball_body ] [ gravity_force ] []
      [ ForEach ("b", Some cond, [ Assign ("x", Float 1.0) ]) ]
  in
  assert (not (has_error "condition must be boolean" prog))

(* -------------------------------------------------- *)
(* 21. PropAssign — read-only field protection        *)
(* -------------------------------------------------- *)

let test_prop_assign_readonly_error _ =
  let prog =
    minimal_prog [ ball_body ] [ gravity_force ] []
      [ PropAssign (Ident "ball", "pos", Tuple (Float 0.0, Float 0.0)) ]
  in
  assert (has_error "read-only physics field" prog)

let test_prop_assign_undeclared_warns _ =
  let prog =
    minimal_prog [ ball_body ] [ gravity_force ] []
      [ PropAssign (Ident "ball", "health", Float 100.0) ]
  in
  assert (has_warn "assigning to undeclared property" prog)

let test_prop_assign_declared_ok _ =
  let b = { ball_body with properties = [ ("health", Float 100.0) ] } in
  let prog =
    minimal_prog [ b ] [ gravity_force ] []
      [ PropAssign (Ident "ball", "health", Float 50.0) ]
  in
  assert (not (has_error "read-only" prog));
  assert (not (has_warn "undeclared property" prog))

(* clean: assigning to multiple declared properties produces no errors *)
let test_prop_assign_declared_passes _ =
  let b =
    {
      ball_body with
      properties = [ ("energy", Float 100.0); ("shield", Float 50.0) ];
    }
  in
  let prog =
    minimal_prog [ b ] [ gravity_force ] []
      [
        PropAssign (Ident "ball", "energy", Float 80.0);
        PropAssign (Ident "ball", "shield", Float 30.0);
      ]
  in
  assert (not (has_error "read-only" prog));
  assert (not (has_warn "undeclared property" prog))

(* -------------------------------------------------- *)
(* Suite Assembly                                     *)
(* -------------------------------------------------- *)

let tests =
  "checker tests"
  >::: [
         (* window *)
         "window_ok" >:: test_window_ok;
         "window_zero_width" >:: test_window_zero_width;
         "window_negative_height" >:: test_window_negative_height;
         "window_positive_passes" >:: test_window_positive_passes;
         (* empty / no forces *)
         "no_bodies_warns" >:: test_no_bodies_warns;
         "no_forces_warns" >:: test_no_forces_warns;
         "bodies_and_forces_ok" >:: test_with_bodies_and_forces_no_warn;
         "valid_program_passes" >:: test_valid_program_passes;
         (* duplicate bodies *)
         "duplicate_body_error" >:: test_duplicate_body_error;
         "unique_body_names_ok" >:: test_unique_body_names_ok;
         "two_distinct_bodies_passes" >:: test_two_distinct_bodies_passes;
         (* reserved body names *)
         "reserved_body_name_error" >:: test_reserved_body_name_error;
         "valid_body_name_ok" >:: test_valid_body_name_ok;
         "body_name_keyword_prefix_ok" >:: test_body_name_keyword_prefix_ok;
         (* mass *)
         "dynamic_no_mass_warns" >:: test_dynamic_no_mass_warns;
         "static_with_mass_warns" >:: test_static_with_mass_warns;
         "negative_mass_error" >:: test_negative_mass_error;
         "zero_mass_error" >:: test_zero_mass_error;
         "positive_mass_passes" >:: test_positive_mass_passes;
         "static_no_mass_passes" >:: test_static_no_mass_passes;
         (* vectors *)
         "pos_not_tuple_error" >:: test_pos_not_tuple_error;
         "vel_not_tuple_error" >:: test_vel_not_tuple_error;
         "pos_tuple_ok" >:: test_pos_tuple_ok;
         "valid_vectors_passes" >:: test_valid_vectors_passes;
         (* shape dims *)
         "circle_negative_radius_error" >:: test_circle_negative_radius_error;
         "rect_zero_width_error" >:: test_rect_zero_width_error;
         "rect_negative_height_error" >:: test_rect_negative_height_error;
         "valid_circle_passes" >:: test_valid_circle_passes;
         "valid_rect_passes" >:: test_valid_rect_passes;
         (* body field access *)
         "radius_on_rect_error" >:: test_radius_on_rect_error;
         "width_on_circle_error" >:: test_width_on_circle_error;
         "force_on_static_error" >:: test_force_on_static_error;
         "pos_on_dynamic_ok" >:: test_pos_on_dynamic_ok;
         "radius_on_circle_passes" >:: test_radius_on_circle_passes;
         "width_on_rect_passes" >:: test_width_on_rect_passes;
         "force_on_dynamic_passes" >:: test_force_on_dynamic_passes;
         (* restitution *)
         "restitution_above_one_error" >:: test_restitution_above_one_error;
         "restitution_negative_error" >:: test_restitution_negative_error;
         "restitution_zero_ok" >:: test_restitution_zero_ok;
         "restitution_one_ok" >:: test_restitution_one_ok;
         "restitution_mid_passes" >:: test_restitution_mid_passes;
         (* force targets *)
         "force_unknown_target_error" >:: test_force_unknown_target_error;
         "force_known_target_ok" >:: test_force_known_target_ok;
         "force_no_target_ok" >:: test_force_no_target_ok;
         "force_targets_one_of_two" >:: test_force_targets_one_of_two_passes;
         (* force lambda *)
         "force_returns_num_error" >:: test_force_returns_num_error;
         "force_returns_tuple_ok" >:: test_force_returns_tuple_ok;
         "force_not_lambda_error" >:: test_force_not_lambda_error;
         "force_constant_tuple_passes" >:: test_force_constant_tuple_passes;
         (* run assign *)
         "run_assign_type_error" >:: test_run_assign_type_error;
         "run_assign_ok" >:: test_run_assign_ok;
         "run_assign_reserved_error" >:: test_run_assign_reserved_name_error;
         "run_assign_tuple_passes" >:: test_run_assign_tuple_passes;
         (* run if *)
         "run_if_non_bool_error" >:: test_run_if_non_bool_cond_error;
         "run_if_float_literal_warns" >:: test_run_if_float_literal_warns;
         "run_if_bool_ok" >:: test_run_if_bool_cond_ok;
         "run_if_else_passes" >:: test_run_if_else_passes;
         (* run undef *)
         "run_undef_ident_error" >:: test_run_undef_ident_error;
         "run_body_ident_ok" >:: test_run_body_ident_ok;
         "run_global_in_scope" >:: test_run_global_in_scope;
         "run_sequential_assign_passes" >:: test_run_sequential_assign_passes;
         (* impulse *)
         "impulse_non_tuple_error" >:: test_impulse_non_tuple_error;
         "impulse_tuple_ok" >:: test_impulse_tuple_ok;
         "impulse_expr_tuple_passes" >:: test_impulse_expr_tuple_passes;
         (* div zero *)
         "div_zero_error" >:: test_div_zero_error;
         "div_nonzero_ok" >:: test_div_nonzero_ok;
         "div_by_var_passes" >:: test_div_by_var_passes;
         (* global reserved *)
         "global_reserved_error" >:: test_global_reserved_error;
         "global_valid_ok" >:: test_global_valid_ok;
         "multiple_globals_pass" >:: test_multiple_globals_pass;
         (* global type mismatch *)
         "global_type_mismatch_error" >:: test_global_type_mismatch_error;
         "global_valid_num_ok" >:: test_global_valid_num_ok;
         "global_tuple_passes" >:: test_global_tuple_passes;
         (* run params *)
         "run_zero_steps_error" >:: test_run_zero_steps_error;
         "run_negative_dt_error" >:: test_run_negative_dt_error;
         "run_valid_params_ok" >:: test_run_valid_params_ok;
         "run_large_steps_passes" >:: test_run_large_steps_passes;
         (* foreach *)
         "foreach_non_bool_cond_error" >:: test_foreach_non_bool_cond_error;
         "foreach_bool_cond_ok" >:: test_foreach_bool_cond_ok;
         "foreach_no_cond_passes" >:: test_foreach_no_cond_passes;
         "foreach_body_field_cond_passes"
         >:: test_foreach_body_field_cond_passes;
         (* prop assign *)
         "prop_assign_readonly_error" >:: test_prop_assign_readonly_error;
         "prop_assign_undeclared_warns" >:: test_prop_assign_undeclared_warns;
         "prop_assign_declared_ok" >:: test_prop_assign_declared_ok;
         "prop_assign_declared_passes" >:: test_prop_assign_declared_passes;
       ]

let _ = run_test_tt_main tests
