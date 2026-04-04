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

let _parse_fails src =
  try
    ignore (parse src);
    assert_failure "Expected ParseError but got none"
  with ParseError _ -> ()

(* -------------------------------------------------- *)
(* Expressions                                        *)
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
  assert_equal (Some (Float 1.0)) b.mass

(* -------------------------------------------------- *)
(* Run block                                          *)
(* -------------------------------------------------- *)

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
  let prog =
    parse_ok
      {|
    body ball { pos = (0.0, 10.0) vel = (1.0, 0.0) mass = 1.0 shape = circle(5.0) }
    run { steps = 10.0 dt = 0.1 }
    if ball.pos.y < 0.0 { bounce = ball.vel.y * -1.0 }
  |}
  in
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
          ],
          None );
      (* Fixed: Added 3rd argument None *)
    ]
    prog.run.body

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
  assert_equal [ Assign ("gravity", Float 9.8) ] prog.globals;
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
          ],
          None );
      (* Fixed: Added 3rd argument None *)
    ]
    prog.run.body

(* -------------------------------------------------- *)
(* Suite                                              *)
(* -------------------------------------------------- *)

let tests =
  "parser tests"
  >::: [
         "expr_float" >:: test_expr_float;
         "expr_tuple" >:: test_expr_tuple;
         "expr_mul_precedence" >:: test_expr_mul_precedence;
         "expr_left_assoc" >:: test_expr_left_assoc;
         "expr_grouping" >:: test_expr_grouping;
         "expr_unary_double_neg" >:: test_expr_unary_double_neg;
         "expr_cmp" >:: test_expr_cmp;
         "expr_logical" >:: test_expr_logical;
         "expr_if_then_else" >:: test_expr_if_then_else;
         "expr_postfix_chain" >:: test_expr_postfix_chain;
         "expr_lambda" >:: test_expr_lambda;
         "window_explicit" >:: test_window_explicit;
         "body_static" >:: test_body_static;
         "body_dynamic" >:: test_body_dynamic;
         "run_assign" >:: test_run_assign;
         "run_if_stmt" >:: test_run_if_stmt;
         "full_program" >:: test_full_program;
       ]

let _ = run_test_tt_main tests
