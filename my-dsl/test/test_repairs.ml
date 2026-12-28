(* Programs that went wrong in the course version of the lexer, the parser and
   the checker. The comments say what happened. (Repairs in the generated Python
   are tested in test_generated.py, the full text of messages in messages.t.) *)

open OUnit2
open My_dsl

let ball =
  "body ball { mass = 1.0 pos = (400.0, 300.0) vel = (0.0, 0.0) shape = \
   circle(10.0) energy = 5.0 }\n"

let floor = "body floor { pos = (400.0, 10.0) shape = box(800.0, 20.0) }\n"
let run = "run { steps = 100 dt = 0.016 }\n"
let compile source = Compile.compile ~file:"test.phys" source

let contains part text =
  let n = String.length part in
  List.exists
    (fun i -> String.sub text i n = part)
    (List.init (max 0 (String.length text - n + 1)) Fun.id)

(* The program has exactly one error, at this place and with this text. *)
let rejects name source (line, col) part =
  name >:: fun _ ->
  let { Compile.python; messages; _ } = compile source in
  assert_equal None python;
  match
    List.filter (fun (m : Compile.message) -> m.severity = Error) messages
  with
  | [ { place = Some place; text; _ } ] ->
      let show (a, b) = Printf.sprintf "%d:%d %s" a b text in
      assert_equal ~printer:show (line, col) (place.line, place.col);
      assert_bool text (contains part text)
  | errors ->
      let texts = List.map (fun (m : Compile.message) -> m.text) errors in
      assert_failure ("not exactly one error: " ^ String.concat " | " texts)

let accepts name source =
  name >:: fun _ ->
  let { Compile.python; messages; _ } = compile source in
  let texts = List.map (fun (m : Compile.message) -> m.text) messages in
  assert_bool (String.concat " | " texts) (python <> None)

let lexer =
  [
    (* became "inf", which Python does not know *)
    rejects "number too large" ("g = 1e999\n" ^ ball ^ run) (1, 5) "too large";
    (* a syntax error in Python *)
    rejects "string over two lines" (run ^ "print(\"a\nb\")") (2, 7)
      "not closed";
    (* an exception that nobody caught *)
    rejects "string without an end" (run ^ "print(\"abc") (2, 7) "not closed";
    rejects "not a text file" "\xff\xfe" (1, 1) "UTF-8";
    rejects "unknown character after a symbol of two characters"
      (run ^ "x = 1.0 >= ?") (2, 12) "Unexpected character '?'";
    (* ended with "Stack overflow" *)
    rejects "100000 statements"
      (run ^ String.concat "" (List.init 100_000 (fun _ -> "x = 1.0\n")))
      (16665, 5) "too long";
  ]

let parser =
  [
    (* everything behind this bracket was silently ignored *)
    rejects "one bracket too many"
      (run ^ "print(1.0)\n}\nprint(2.0)")
      (3, 1) "closes nothing";
    (* any token was taken as the name of a property *)
    rejects "sign as a property" (ball ^ run ^ "ball.+ = 5.0") (3, 6) "'+'";
    (* "(seen) {" was read as the start of a function *)
    accepts "condition in brackets"
      ("seen = false\n" ^ ball ^ run ^ "if (seen) { print(1.0) }");
    accepts "condition with not"
      ("seen = false\n" ^ ball ^ run ^ "if not (seen) { print(1.0) }");
    (* ended with "Stack overflow" *)
    rejects "40000 brackets"
      ("x = " ^ String.make 40_000 '(')
      (1, 95) "nested too deeply";
    (* Python can't read more than 20 loops inside each other *)
    rejects "21 loops"
      (run
      ^ String.concat ""
          (List.init 21 (fun i -> Printf.sprintf "foreach (b%d) {\n" i))
      ^ String.make 21 '}')
      (18, 1) "nested too deeply";
    (* the value that counted was the first one for a property, the last one for a
       field; now it is always the last one, with a warning *)
    ( "property given twice" >:: fun _ ->
      let source =
        "body a { pos = (1.0, 2.0) shape = circle(3.0) k = 1.0 k = 2.0 }\n"
        ^ run
      in
      let prog = Parser.parse source in
      assert_equal [ ("k", Ast.Float 2.0) ] (List.hd prog.bodies).properties;
      let has_warning (m : Compile.message) = contains "given twice" m.text in
      assert_bool "no warning"
        (List.exists has_warning (compile source).messages) );
  ]

let checker =
  [
    (* NameError in Python *)
    rejects "global uses a body"
      ("g = ball.mass\n" ^ ball ^ run)
      (1, 5) "before it was declared";
    rejects "body uses a later body"
      ("body a { pos = ball.pos shape = circle(3.0) }\n" ^ ball ^ run)
      (1, 16) "before it was declared";
    (* the checker never ended: "Stack overflow" *)
    rejects "property uses itself"
      ("body a { pos = (1.0, 2.0) shape = circle(3.0) k = a.k }\n" ^ run)
      (1, 51) "before it was declared";
    (* TypeError in Python, some steps later *)
    rejects "variable changes its type"
      ("x = 1.0\n" ^ ball ^ run ^ "if time > 1.0 { x = (1.0, 2.0) }")
      (4, 17) "is a number and can't become a vector";
    rejects "property changes its type"
      (ball ^ run ^ "ball.energy = (1.0, 2.0)")
      (3, 6) "is a number and can't become a vector";
    rejects "wrong value for a property"
      (ball ^ run ^ "ball.energy = (1.0, 2.0) + 3.0")
      (3, 15) "'+' needs";
    rejects "variable with the name of a body"
      (ball ^ run ^ "ball = 3.0")
      (3, 1) "is a body";
    rejects "property with two types"
      ("body a { pos = (1.0, 2.0) shape = circle(3.0) k = 1.0 }\n\
        body b { pos = (9.0, 2.0) shape = circle(3.0) k = (1.0, 2.0) }\n" ^ run
     ^ "foreach (c) { x = c.k + 1.0 }")
      (4, 19) "different types";
    (* KeyError in Python *)
    rejects "unknown property of a loop variable"
      (ball ^ run ^ "foreach (b) { print(b.enrgy) }")
      (3, 23) "Did you mean 'energy'?";
    (* the loop overwrote the body, and the ball was gone *)
    rejects "loop variable with the name of a body"
      (ball ^ run ^ "foreach (ball) { }")
      (3, 10) "already in use";
    (* an exception in the code generator *)
    rejects "function as a value"
      (ball ^ run ^ "ball.energy = (b) { 1.0 }")
      (3, 15) "can only stand in a force";
    (* accepted, because -1.0 is "minus 1.0" in the tree and not a number *)
    rejects "negative radius"
      ("body a { pos = (1.0, 2.0) shape = circle(-3.0) }\n" ^ run)
      (1, 42) "must be positive";
    rejects "negative restitution"
      ("body a { pos = (1.0, 2.0) shape = circle(3.0) restitution = -0.5 }\n"
     ^ run)
      (1, 61) "between 0 and 1";
    rejects "less than one step"
      (ball ^ "run { steps = 0.5 dt = 0.016 }")
      (2, 15) "at least 1";
    rejects "window that is too large"
      ("1e9 600.0\n" ^ ball ^ run)
      (1, 1) "from 1 to 16384";
    (* was reported twice *)
    rejects "one mistake, one message"
      ("a = b + 1.0\n" ^ ball ^ run)
      (1, 5) "'b' is used before";
    rejects "one read-only field, one message"
      (ball ^ run ^ "ball.mass = 2.0")
      (3, 6) "read-only";
    (* the parameter was taken for the body with the same name *)
    accepts "parameter with the name of a box"
      (ball ^ floor
     ^ "force { (floor) { (floor.radius, 0.0) } targets = (ball) }\n" ^ run);
    (* each body doubled the time of the checker: hours for these 60 *)
    accepts "long chain of properties"
      ("body b0 { pos = (1.0, 2.0) shape = circle(3.0) k = 1.0 }\n"
      ^ String.concat ""
          (List.init 60 (fun i ->
               Printf.sprintf
                 "body b%d { pos = (1.0, 2.0) shape = circle(3.0) k = b%d.k + \
                  b%d.k }\n"
                 (i + 1) i i))
      ^ run);
  ]

let () =
  run_test_tt_main
    ("repairs"
    >::: [ "lexer" >::: lexer; "parser" >::: parser; "checker" >::: checker ])
