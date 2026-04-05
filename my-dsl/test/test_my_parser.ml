open OUnit2
open My_dsl.Parser
open My_dsl.Ast
open My_dsl.My_utils
open My_dsl.Tokenizer

let parse_expr_test src =
  let ps = make_parser (tokenize (explode src)) in
  parse_expr ps

let parse_ok src =
  try parse src
  with ParseError msg -> assert_failure ("Unexpected ParseError: " ^ msg)

let parse_fails src =
  try
    ignore (parse src);
    assert_failure "Expected ParseError but got none"
  with ParseError _ -> ()

(* -------------------------------------------------- *)
(* Expressions — keep precedence, postfix, lambda     *)
(* -------------------------------------------------- *)

let test_expr_float _ = assert_equal (Float 1.5) (parse_expr_test "1.5")

let test_expr_tuple _ =
  assert_equal (Tuple (Float 1.0, Float 2.0)) (parse_expr_test "(1.0, 2.0)")

let test_expr_mul_precedence _ =
  assert_equal
    (Binary (Float 1.0, Add, Binary (Float 2.0, Mul, Float 3.0)))
    (parse_expr_test "1.0 + 2.0 * 3.0")

let test_expr_left_assoc _ =
  assert_equal
    (Binary (Binary (Float 1.0, Add, Float 2.0), Add, Float 3.0))
    (parse_expr_test "1.0 + 2.0 + 3.0")

let test_expr_grouping _ =
  assert_equal
    (Binary (Float 3.0, Mul, Binary (Float 1.0, Add, Float 2.0)))
    (parse_expr_test "3.0 * (1.0 + 2.0)")

let test_expr_unary_double_neg _ =
  assert_equal (Unary (Neg, Unary (Neg, Float 1.5))) (parse_expr_test "--1.5")

let test_expr_cmp _ =
  assert_equal (Binary (Ident "a", Gt, Float 1.0)) (parse_expr_test "a > 1.0")

let test_expr_logical _ =
  assert_equal
    (Logical (Not (Ident "a"), And, Ident "b"))
    (parse_expr_test "not a and b")

let test_expr_if_then_else _ =
  assert_equal
    (IfExpr (Binary (Ident "a", Gt, Float 1.0), Float 2.0, Float 3.0))
    (parse_expr_test "if a > 1.0 then 2.0 else 3.0")

let test_expr_postfix_chain _ =
  assert_equal
    (Component (BodyField (Ident "b", Pos), X))
    (parse_expr_test "b.pos.x")

let test_expr_lambda _ =
  assert_equal
    (Lambda ("b", "time", Component (BodyField (Ident "b", Pos), X)))
    (parse_expr_test "(b) { b.pos.x }")

let test_expr_lambda_with_if _ =
  assert_equal
    (Lambda
       ( "b",
         "time",
         IfExpr
           ( Binary (Component (BodyField (Ident "b", Pos), Y), Lt, Float 0.0),
             Tuple (Float 0.0, Float 9.8),
             Tuple (Float 0.0, Unary (Neg, Float 9.8)) ) ))
    (parse_expr_test "(b) { if b.pos.y < 0.0 then (0.0, 9.8) else (0.0, -9.8) }")

(* -------------------------------------------------- *)
(* Window                                             *)
(* -------------------------------------------------- *)

let test_window_explicit _ =
  let prog =
    parse_ok
      {|
    1920.0 1080.0
    body floor { pos = (0.0, 0.0) shape = box(100.0, 5.0) }
    run { steps = 10.0 dt = 0.1 }
  |}
  in
  assert_equal (Float 1920.0) prog.window.width;
  assert_equal (Float 1080.0) prog.window.height

let test_window_default _ =
  let prog =
    parse_ok
      {|
    body floor { pos = (0.0, 0.0) shape = box(100.0, 5.0) }
    run { steps = 10.0 dt = 0.1 }
  |}
  in
  assert_equal (Float 800.0) prog.window.width;
  assert_equal (Float 600.0) prog.window.height

(* -------------------------------------------------- *)
(* Body                                               *)
(* -------------------------------------------------- *)

let test_body_static _ =
  let prog =
    parse_ok
      {|
    body floor { pos = (0.0, 0.0) shape = box(100.0, 5.0) }
    run { steps = 10.0 dt = 0.1 }
  |}
  in
  let b = List.hd prog.bodies in
  assert_equal "floor" b.name;
  assert_equal Static b.body_type;
  assert_equal None b.mass;
  assert_equal None b.vel;
  assert_equal (Rectangle (Float 100.0, Float 5.0)) b.shape

let test_body_dynamic _ =
  let prog =
    parse_ok
      {|
    body ball {
      pos = (0.0, 10.0) vel = (1.0, 0.0)
      mass = 1.0 shape = circle(5.0)
    }
    run { steps = 10.0 dt = 0.1 }
  |}
  in
  let b = List.hd prog.bodies in
  assert_equal "ball" b.name;
  assert_equal Dynamic b.body_type;
  assert_equal (Some (Float 1.0)) b.mass;
  assert_equal (Circle (Float 5.0)) b.shape

let test_body_any_field_order _ =
  let prog =
    parse_ok
      {|
    body ball {
      shape = circle(5.0) mass = 1.0
      vel = (1.0, 0.0) pos = (0.0, 10.0)
    }
    run { steps = 10.0 dt = 0.1 }
  |}
  in
  assert_equal Dynamic (List.hd prog.bodies).body_type

let test_body_missing_pos _ =
  parse_fails
    {| body ball { shape = circle(5.0) } run { steps = 10.0 dt = 0.1 } |}

let test_body_missing_shape _ =
  parse_fails {| body ball { pos = (0.0, 0.0) } run { steps = 10.0 dt = 0.1 } |}

let test_body_vel_without_mass _ =
  parse_fails
    {|
    body ball { pos = (0.0, 0.0) vel = (1.0, 0.0) shape = circle(5.0) }
    run { steps = 10.0 dt = 0.1 }
  |}

let test_body_mass_without_vel _ =
  parse_fails
    {|
    body ball { pos = (0.0, 0.0) mass = 1.0 shape = circle(5.0) }
    run { steps = 10.0 dt = 0.1 }
  |}

(* -------------------------------------------------- *)
(* Force                                              *)
(* -------------------------------------------------- *)

let test_force_no_targets _ =
  let prog =
    parse_ok
      {|
    body ball { pos = (0.0, 10.0) vel = (1.0, 0.0) mass = 1.0 shape = circle(5.0) }
    force { (b) { (0.0, -9.8) } }
    run { steps = 10.0 dt = 0.1 }
  |}
  in
  let f = List.hd prog.forces in
  assert_equal None f.targets;
  assert_equal
    (Lambda ("b", "time", Tuple (Float 0.0, Unary (Neg, Float 9.8))))
    f.lambda

let test_force_with_targets _ =
  let prog =
    parse_ok
      {|
    body ball { pos = (0.0, 10.0) vel = (1.0, 0.0) mass = 1.0 shape = circle(5.0) }
    force { (b) { (0.0, -9.8) } targets = (ball) }
    run { steps = 10.0 dt = 0.1 }
  |}
  in
  assert_equal (Some [ "ball" ]) (List.hd prog.forces).targets

let test_force_if_lambda _ =
  let prog =
    parse_ok
      {|
    body ball { pos = (0.0, 10.0) vel = (1.0, 0.0) mass = 1.0 shape = circle(5.0) }
    force { (b) { if b.pos.y < 0.0 then (0.0, 9.8) else (0.0, -9.8) } }
    run { steps = 10.0 dt = 0.1 }
  |}
  in
  assert_equal
    (Lambda
       ( "b",
         "time",
         IfExpr
           ( Binary (Component (BodyField (Ident "b", Pos), Y), Lt, Float 0.0),
             Tuple (Float 0.0, Float 9.8),
             Tuple (Float 0.0, Unary (Neg, Float 9.8)) ) ))
    (List.hd prog.forces).lambda

(* -------------------------------------------------- *)
(* Run block                                          *)
(* -------------------------------------------------- *)

let test_run_steps_dt _ =
  let prog =
    parse_ok
      {|
    body floor { pos = (0.0, 0.0) shape = box(100.0, 5.0) }
    run { steps = 100.0 dt = 0.016 }
  |}
  in
  assert_equal (Float 100.0) prog.run.steps;
  assert_equal (Float 0.016) prog.run.dt

let test_run_assign _ =
  let prog =
    parse_ok
    {|
    body floor { pos = (0.0, 0.0) shape = box(100.0, 5.0) }
    run { steps = 10.0 dt = 0.1 }
    x = 1.0 + 2.0
  |}
  in
  assert_equal
    [ Assign ("x", Binary (Float 1.0, Add, Float 2.0)) ]
    prog.run.body

let test_run_if_stmt _ =
  let prog = parse_ok "run { steps=10.0 dt=0.1 } if ball.pos.y < 0.0 { x = 1.0 }" in
  assert_equal
    [ If (Binary (Component (BodyField (Ident "ball", Pos), Y), Lt, Float 0.0),
          [ Assign ("x", Float 1.0) ], 
          None) ]
    prog.run.body

(* -------------------------------------------------- *)
(* Globals                                            *)
(* -------------------------------------------------- *)

let test_globals _ =
  let prog =
    parse_ok
      {|
    gravity = 9.8
    scale = 2.0
    body floor { pos = (0.0, 0.0) shape = box(100.0, 5.0) }
    run { steps = 10.0 dt = 0.1 }
  |}
  in
  assert_equal
    [ Assign ("gravity", Float 9.8); Assign ("scale", Float 2.0) ]
    prog.globals

(* -------------------------------------------------- *)
(* Full program                                       *)
(* -------------------------------------------------- *)

let test_full_program _ =
  let prog =
    parse_ok
      {|
    1920.0 1080.0
    gravity = 9.8
    body ball {
      pos = (0.0, 10.0) vel = (1.0, 0.0)
      mass = 1.0 shape = circle(5.0)
    }
    body floor { pos = (0.0, 0.0) shape = box(100.0, 5.0) }
    force { (b) { (0.0, -1.0 * gravity) } targets = (ball) }
    run { steps = 100.0 dt = 0.016 }
    if ball.pos.y < 0.0 { bounce = ball.vel.y * -1.0 }
  |}
  in
  assert_equal (Float 1920.0) prog.window.width;
  assert_equal (Float 1080.0) prog.window.height;
  assert_equal [ Assign ("gravity", Float 9.8) ] prog.globals;
  let ball = List.nth prog.bodies 0 in
  let floor = List.nth prog.bodies 1 in
  assert_equal "ball" ball.name;
  assert_equal Dynamic ball.body_type;
  assert_equal (Tuple (Float 0.0, Float 10.0)) ball.pos;
  assert_equal (Some (Float 1.0)) ball.mass;
  assert_equal (Some (Tuple (Float 1.0, Float 0.0))) ball.vel;
  assert_equal (Circle (Float 5.0)) ball.shape;
  assert_equal "floor" floor.name;
  assert_equal Static floor.body_type;
  assert_equal (Rectangle (Float 100.0, Float 5.0)) floor.shape;
  assert_equal (Some [ "ball" ]) (List.hd prog.forces).targets;
  assert_equal (Float 100.0) prog.run.steps;
  assert_equal (Float 0.016) prog.run.dt;
  assert_equal
    [
      If
        ( Binary (Component (BodyField (Ident "ball", Pos), Y), Lt, Float 0.0),
          [
            Assign
              ( "bounce",
                Binary
                  ( Component (BodyField (Ident "ball", Vel), Y),
                    Mul,
                    Unary (Neg, Float 1.0) ) );
          ], None );
    ]
    prog.run.body

(* -------------------------------------------------- *)
(* Suite                                              *)
(* -------------------------------------------------- *)
(* -------------------------------------------------- *)
(* New Physics and Math Features                      *)
(* -------------------------------------------------- *)

let test_expr_magnitude _ =
  assert_equal (Magnitude (Ident "v")) (parse_expr_test "mag(v)")

let test_expr_polar_to_rec _ =
  assert_equal 
    (PolarToRec (Float 100.0, Float 0.0)) 
    (parse_expr_test "polar_to_rec(100.0, 0.0)")

let test_stmt_impulse _ =
  let prog = parse_ok "run { steps=1.0 dt=0.1 } impulse(ball1, (0.0, 10.0))" in
  assert_equal 
    [ Impulse (Ident "ball1", Tuple (Float 0.0, Float 10.0)) ] 
    prog.run.body

(* -------------------------------------------------- *)
(* Suite Assembly                                     *)
(* -------------------------------------------------- *)

let tests =
  "parser tests"
  >::: [
         "expr_magnitude"      >:: test_expr_magnitude;
         "expr_polar_to_rec"   >:: test_expr_polar_to_rec;
         "stmt_impulse"        >:: test_stmt_impulse;
         "expr_float"          >:: test_expr_float;
         "expr_tuple"          >:: test_expr_tuple;
         "expr_mul_precedence" >:: test_expr_mul_precedence;
         "expr_left_assoc"     >:: test_expr_left_assoc;
         "expr_grouping"       >:: test_expr_grouping;
         "expr_unary_double_neg" >:: test_expr_unary_double_neg;
         "expr_cmp"            >:: test_expr_cmp;
         "expr_logical"        >:: test_expr_logical;
         "expr_if_then_else"   >:: test_expr_if_then_else;
         "expr_postfix_chain"  >:: test_expr_postfix_chain;
         "expr_lambda"         >:: test_expr_lambda;
         "expr_lambda_with_if" >:: test_expr_lambda_with_if;
         "window_explicit"     >:: test_window_explicit;
         "window_default"      >:: test_window_default;
         "body_static"         >:: test_body_static;
         "body_dynamic"        >:: test_body_dynamic;
         "body_any_field_order" >:: test_body_any_field_order;
         "body_missing_pos"    >:: test_body_missing_pos;
         "body_missing_shape"  >:: test_body_missing_shape;
         "body_vel_no_mass"    >:: test_body_vel_without_mass;
         "body_mass_no_vel"    >:: test_body_mass_without_vel;
         "force_no_targets"    >:: test_force_no_targets;
         "force_with_targets"  >:: test_force_with_targets;
         "force_if_lambda"     >:: test_force_if_lambda;
         "run_steps_dt"        >:: test_run_steps_dt;
         "run_assign"          >:: test_run_assign;
         "run_if_stmt"         >:: test_run_if_stmt;
         "globals"             >:: test_globals;
         "full_program"        >:: test_full_program;
       ]

let _ = run_test_tt_main tests