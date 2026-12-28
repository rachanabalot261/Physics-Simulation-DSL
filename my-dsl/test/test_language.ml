(* The rules of docs/LANGUAGE.md, each with a small program: some that the
   compiler must accept, some that it must accept with a warning, and some that it
   must reject for the right reason. *)

open OUnit2
open My_dsl

let b =
  "body b { mass = 2.0 pos = (400.0, 300.0) vel = (10.0, 0.0) shape = \
   circle(10.0) tags = (\"t\") k = 1.0 }\n"

let w = "body w { pos = (400.0, 10.0) shape = box(800.0, 20.0) }\n"
let run = "run { steps = 2 dt = 0.016 }\n"

(* A scene with statements behind it, and a scene with one force *)
let after_run code = b ^ w ^ run ^ code
let with_force force = b ^ w ^ "force { " ^ force ^ " }\n" ^ run

let accepted =
  [
    ("window is optional", b ^ run);
    ("largest window", "16384 1\n" ^ b ^ run);
    ("comments", "# one\n" ^ b ^ run ^ "# two");
    ("digits and _ in a name", "a_1 = 1.0\n" ^ b ^ run);
    ("global uses the one above", "a = 1.0\nc = a\n" ^ b ^ run);
    ( "body uses the one above",
      b ^ "body c { pos = b.pos + (50.0, 50.0) shape = circle(1.0) }\n" ^ run );
    ("numbers", "a = 5\nc = 3.14e2\n" ^ b ^ run);
    ("escapes", after_run {|print("a\"b\\c\nd\te")|});
    ("steps calculated", b ^ "run { steps = 10.0 / 0.016 dt = 0.016 }");
    ("one step", b ^ "run { steps = 1 dt = 0.016 }");
    ( "vectors",
      after_run
        "x = (1.0, 2.0) * 2.0 y = 2.0 * x z = x / 2.0 + y - x u = -(1.0, 2.0)"
    );
    ("logic", after_run "x = not true and false or true");
    ("bodies are equal", after_run "foreach (c) { if c == b { print(c) } }");
    ("mass of a static body", after_run "print(w.mass)");
    ("force of a dynamic body", after_run "print(b.force, b.accel)");
    ("part of any vector", after_run "x = (b.pos - b.vel).y");
    ( "polar coordinates",
      after_run "x = polar_to_rec(1.0, 2.0) y = rec_to_polar(b.pos)" );
    ("tags", after_run "foreach (c, c.hastag(\"t\")) { print(c.pos) }");
    ( "if in an else block",
      after_run "if true { x = 1.0 } else { if false { x = 2.0 } }" );
    ("impulse on a static body", after_run "impulse(w, (1.0, 2.0))");
    ("time and dt in a force", with_force "(c) { (time, dt) }");
    ( "targets and target_tags",
      with_force "(c) { (0.0, 1.0) } targets = (b) target_tags = (\"t\")" );
  ]

let warned =
  [
    ("no bodies", run, "no bodies");
    ( "field given twice",
      "body c { pos = (1.0, 2.0) pos = (3.0, 4.0) shape = circle(1.0) }\n" ^ run,
      "given twice" );
    ("undeclared property", after_run "b.z = 1.0", "undeclared property");
    ( "property with the name of a field",
      "body c { pos = (1.0, 2.0) shape = box(1.0, 2.0) radius = 3.0 }\n" ^ run,
      "built-in field" );
    ( "unknown tag",
      with_force "(c) { (0.0, 1.0) } target_tags = (\"zz\")",
      "no body has the tag" );
    ( "static target",
      with_force "(c) { (0.0, 1.0) } targets = (w)",
      "never moves" );
  ]

let changed_type = "can't become"
let undeclared = "before it was declared"

let rejected =
  [
    ("global behind a body", b ^ "a = 1.0\n" ^ run, "before the first body");
    ("force behind run", after_run "force { (c) { (0.0, 1.0) } }", "'force'");
    ( "targets behind target_tags",
      with_force "(c) { (0.0, 1.0) } target_tags = (\"t\") targets = (b)",
      "'targets'" );
    ("name with _ first", "_a = 1.0\n" ^ run, "starts with a letter");
    ("Python keyword", "class = 1.0\n" ^ b ^ run, "reserved");
    ("reserved word", "screen = 1.0\n" ^ b ^ run, "reserved");
    ( "reserved word as a body",
      "body class { pos = (1.0, 2.0) shape = circle(1.0) }\n" ^ run,
      "reserved" );
    ("reserved word behind run", after_run "class = 1.0", "reserved");
    ("reserved word in a loop", after_run "foreach (class) { }", "reserved");
    ("reserved word in a force", with_force "(class) { (0.0, 1.0) }", "reserved");
    ("no pos", "body c { shape = circle(1.0) }\n" ^ run, "no 'pos'");
    ("no shape", "body c { pos = (1.0, 2.0) }\n" ^ run, "no 'shape'");
    ( "mass without vel",
      "body c { mass = 1.0 pos = (1.0, 2.0) shape = circle(1.0) }\n" ^ run,
      "no 'vel'" );
    ( "vel without mass",
      "body c { vel = (1.0, 2.0) pos = (1.0, 2.0) shape = circle(1.0) }\n" ^ run,
      "no 'mass'" );
    ( "mass of 0",
      "body c { mass = 0.0 vel = (1.0, 2.0) pos = (1.0, 2.0) shape = \
       circle(1.0) }\n" ^ run,
      "mass must be positive" );
    ( "radius of 0",
      "body c { pos = (1.0, 2.0) shape = circle(0.0) }\n" ^ run,
      "radius must be positive" );
    ( "restitution above 1",
      "body c { pos = (1.0, 2.0) shape = circle(1.0) restitution = 1.1 }\n"
      ^ run,
      "between 0 and 1" );
    ("two bodies with one name", b ^ b ^ run, "Duplicate");
    ("body and global with one name", "b = 1.0\n" ^ b ^ run, "already");
    ("window too large", "16385 1\n" ^ b ^ run, "from 1 to 16384");
    ("half a step", b ^ "run { steps = 0.5 dt = 0.016 }", "at least 1");
    ("dt of 0", b ^ "run { steps = 5 dt = 0.0 }", "must be positive");
    ( "steps with a variable",
      "n = 5.0\n" ^ b ^ "run { steps = n dt = 0.016 }",
      "without variables" );
    ("force gives a number", with_force "(c) { 1.0 }", "must return");
    ( "target that is no body",
      with_force "(c) { (0.0, 1.0) } targets = (z)",
      "not a declared body" );
    ("two types compared", after_run "x = 1.0 == true", "'==' needs");
    ("number + vector", after_run "x = 1.0 + (1.0, 2.0)", "'+' needs");
    ("vector * vector", after_run "x = b.pos * b.vel", "'*' needs");
    ("number / vector", after_run "x = 1.0 / b.vel", "'/' needs");
    ("vector ^ number", after_run "x = b.vel ^ 2.0", "'^' needs");
    ("not of a number", after_run "x = not 1.0", "'not' needs");
    ("number as a condition", after_run "if time { x = 1.0 }", "boolean");
    ("two types in one if", after_run "x = if true then 1.0 else false", "same");
    ("mag of two numbers", after_run "x = mag(1.0, 2.0)", "Expected ')'");
    ("division by 0", after_run "x = 1.0 / 0.0", "Division by zero");
    ("radius of a box", after_run "print(w.radius)", "radius not allowed");
    ("width of a circle", after_run "print(b.width)", "not allowed for circle");
    ("force of a static body", after_run "print(w.force)", "only allowed");
    ("read-only field", after_run "b.pos = (1.0, 2.0)", "read-only");
    ("body gets a value", after_run "b = 1.0", "is a body");
    ("else if", after_run "if true { } else if true { }", "no 'else if'");
    ("global changes its type", "g = 1.0\n" ^ b ^ run ^ "g = true", changed_type);
    ("property changes its type", after_run "b.k = true", changed_type);
    ( "variable ends with its block",
      after_run "if true { x = 1.0 } print(x)",
      undeclared );
    ( "loop variable ends with the loop",
      after_run "foreach (c) { } print(c)",
      undeclared );
    ("loop name in use", after_run "foreach (b) { }", "already in use");
    ( "impulse on a number",
      after_run "impulse(1.0, (1.0, 2.0))",
      "must be a body" );
    ("collision with a number", after_run "oncollision(b, k) { }", "'k'");
  ]

(* a wrong name, the known names, and the one that was probably meant *)
let suggestions =
  [
    ("gravty", [ "g"; "gravity" ], Some "gravity");
    ("gravityy", [ "gravity" ], Some "gravity");
    ("enregy", [ "energy" ], Some "energy");
    ("pso", [ "vel"; "pos" ], Some "pos");
    ("planet_11", [ "planet_2"; "planet_1"; "planet_3" ], Some "planet_1");
    ("ball", [ "floor"; "wall_b" ], None);
    ("x", [ "y" ], None);
  ]

let compile source = Compile.compile ~file:"test.phys" source

let texts severity { Compile.messages; _ } =
  List.filter (fun (m : Compile.message) -> m.severity = severity) messages
  |> List.map (fun (m : Compile.message) -> m.text)

let contains part text =
  let n = String.length part in
  List.exists
    (fun i -> String.sub text i n = part)
    (List.init (max 0 (String.length text - n + 1)) Fun.id)

(* exactly one message, and one that says what is wrong *)
let assert_message part = function
  | [ text ] -> assert_bool text (contains part text)
  | texts -> assert_failure ("not one message: " ^ String.concat " | " texts)

let accept (name, source) =
  name >:: fun _ ->
  let result = compile source in
  assert_equal ~printer:(String.concat " | ") []
    (texts Error result @ texts Warning result);
  assert_bool "no Python program" (result.python <> None)

let warn (name, source, part) =
  name >:: fun _ ->
  let result = compile source in
  assert_message part (texts Warning result);
  assert_bool "no Python program" (result.python <> None)

let reject (name, source, part) =
  name >:: fun _ ->
  let result = compile source in
  assert_message part (texts Error result);
  assert_bool "a Python program in spite of the error" (result.python = None)

let suggest (name, known, meant) =
  name >:: fun _ ->
  let show = Option.value ~default:"nothing" in
  assert_equal ~printer:show meant (Suggest.nearest name known)

let () =
  run_test_tt_main
    ("language"
    >::: [
           "accepted" >::: List.map accept accepted;
           "accepted with a warning" >::: List.map warn warned;
           "rejected" >::: List.map reject rejected;
           "nearest name" >::: List.map suggest suggestions;
         ])
