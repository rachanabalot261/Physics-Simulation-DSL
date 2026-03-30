(* -------------------------------------------------- *)
(* codegen.ml                                         *)
(* Translates PhySim AST into Python + Pygame code    *)
(* -------------------------------------------------- *)

open Ast

(* -------------------------------------------------- *)
(* Buffer                                             *)
(* -------------------------------------------------- *)

let buf = Buffer.create 2048
let emit line = Buffer.add_string buf (line ^ "\n")
let emit_blank () = Buffer.add_string buf "\n"
let get_code () = Buffer.contents buf

let write_output code =
  let path = Filename.concat (Sys.getcwd ()) "generated/output.py" in
  let oc = open_out path in
  output_string oc code;
  close_out oc

(* -------------------------------------------------- *)
(* emit_expr                                          *)
(* -------------------------------------------------- *)

let rec emit_expr (e : expr) : string =
  match e with
  | Float f -> Printf.sprintf "%g" f
  | Bool true -> "True"
  | Bool false -> "False"
  | Ident "time" -> "time"
  | Ident name -> name
  | Unary (Neg, e) -> Printf.sprintf "(-%s)" (emit_expr e)
  | Unary (Posv, e) -> emit_expr e
  | Binary (l, op, r) ->
      let s =
        match op with
        | Add -> "+"
        | Sub -> "-"
        | Mul -> "*"
        | Div -> "/"
        | Gt -> ">"
        | Lt -> "<"
        | Ge -> ">="
        | Le -> "<="
        | Eq -> "=="
        | Ne -> "!="
      in
      Printf.sprintf "(%s %s %s)" (emit_expr l) s (emit_expr r)
  | Logical (l, And, r) ->
      Printf.sprintf "(%s and %s)" (emit_expr l) (emit_expr r)
  | Logical (l, Or, r) ->
      Printf.sprintf "(%s or %s)" (emit_expr l) (emit_expr r)
  | Not e -> Printf.sprintf "(not %s)" (emit_expr e)
  | Tuple (x, y) -> Printf.sprintf "[%s, %s]" (emit_expr x) (emit_expr y)
  | BodyField (e, Mass) -> Printf.sprintf "%s[\"mass\"]" (emit_expr e)
  | BodyField (e, Pos) -> Printf.sprintf "%s[\"pos\"]" (emit_expr e)
  | BodyField (e, Vel) -> Printf.sprintf "%s[\"vel\"]" (emit_expr e)
  | Component (e, X) -> Printf.sprintf "%s[0]" (emit_expr e)
  | Component (e, Y) -> Printf.sprintf "%s[1]" (emit_expr e)
  | IfExpr (cond, then_e, else_e) ->
      Printf.sprintf "(%s if %s else %s)" (emit_expr then_e) (emit_expr cond)
        (emit_expr else_e)
  | Lambda _ -> failwith "codegen: Lambda should not appear in emit_expr"

(* -------------------------------------------------- *)
(* emit_header                                        *)
(* -------------------------------------------------- *)

let emit_header (w : window) =
  emit "import pygame";
  emit "import sys";
  emit_blank ();
  emit "pygame.init()";
  emit
    (Printf.sprintf "WIDTH, HEIGHT = %s, %s" (emit_expr w.width)
       (emit_expr w.height));
  emit "screen = pygame.display.set_mode((WIDTH, HEIGHT))";
  emit "pygame.display.set_caption(\"PhySim Simulation\")";
  emit "clock  = pygame.time.Clock()";
  emit_blank ();
  emit "BG_COLOUR      = (40,  40,  45)";
  emit "DYNAMIC_COLOUR = (100, 180, 255)";
  emit "STATIC_COLOUR  = (200, 200, 200)";
  emit_blank ()

(* -------------------------------------------------- *)
(* emit_stmt and emit_globals                         *)
(* -------------------------------------------------- *)

let rec emit_stmt (indent : string) (s : stmt) =
  match s with
  | Assign (name, e) ->
      emit (Printf.sprintf "%s%s = %s" indent name (emit_expr e))
  | If (cond, blk) ->
      emit (Printf.sprintf "%sif %s:" indent (emit_expr cond));
      if blk = [] then emit (Printf.sprintf "%s    pass" indent)
      else List.iter (emit_stmt (indent ^ "    ")) blk

let emit_globals (globals : stmt list) =
  if globals <> [] then begin
    emit "# ---- globals ----";
    List.iter (emit_stmt "") globals;
    emit_blank ()
  end

(* -------------------------------------------------- *)
(* emit_body                                          *)
(* -------------------------------------------------- *)

let emit_body (b : body) =
  let mass_str = match b.mass with Some m -> emit_expr m | None -> "0.0" in
  let pos_str = emit_expr b.pos in
  let vel_str =
    match b.vel with Some v -> emit_expr v | None -> "[0.0, 0.0]"
  in
  let type_str =
    match b.body_type with Dynamic -> "\"dynamic\"" | Static -> "\"static\""
  in
  let radius_str =
    match b.shape with Circle r -> emit_expr r | Rectangle _ -> "0.0"
  in
  let label =
    match b.body_type with Dynamic -> "dynamic" | Static -> "static"
  in
  emit (Printf.sprintf "# %s (%s)" b.name label);
  emit (Printf.sprintf "%s = {" b.name);
  emit (Printf.sprintf "    \"mass\"   : %s," mass_str);
  emit (Printf.sprintf "    \"pos\"    : %s," pos_str);
  emit (Printf.sprintf "    \"vel\"    : %s," vel_str);
  emit (Printf.sprintf "    \"type\"   : %s," type_str);
  emit (Printf.sprintf "    \"radius\" : %s," radius_str);
  emit "}";
  emit_blank ()

(* -------------------------------------------------- *)
(* emit_force                                         *)
(* -------------------------------------------------- *)

let emit_force (i : int) (f : force) =
  let fname = Printf.sprintf "force_%d" i in
  let p1, _p2, body_expr =
    match f.lambda with
    | Lambda (a, b, e) -> (a, b, e)
    | _ -> failwith "codegen: force must have a Lambda node"
  in
  emit (Printf.sprintf "# force function %d" i);
  emit (Printf.sprintf "def %s(%s, time):" fname p1);
  emit (Printf.sprintf "    return %s" (emit_expr body_expr));
  emit_blank ();
  (fname, f.targets)

(* -------------------------------------------------- *)
(* emit_simulation — the main while loop              *)
(* -------------------------------------------------- *)

let emit_simulation (r : run) (bodies : body list)
    (forces : (string * string list option) list) =
  let dyn = List.filter (fun b -> b.body_type = Dynamic) bodies in

  emit "# ---- simulation loop ----";
  emit (Printf.sprintf "dt    = %s" (emit_expr r.dt));
  emit (Printf.sprintf "steps = int(%s)" (emit_expr r.steps));
  emit "step  = 0";
  emit_blank ();
  emit "running = True";
  emit "while running and step < steps:";
  emit "    step += 1";
  emit "    time  = step * dt";
  emit_blank ();

  (* quit event *)
  emit "    for event in pygame.event.get():";
  emit "        if event.type == pygame.QUIT:";
  emit "            pygame.quit()";
  emit "            sys.exit()";
  emit_blank ();

  (* apply forces *)
  emit "    # apply forces";
  List.iter
    (fun (fname, targets) ->
      let target_names =
        match targets with
        | None -> List.map (fun b -> b.name) dyn
        | Some names -> names
      in
      List.iter
        (fun bname ->
          emit (Printf.sprintf "    fx, fy = %s(%s, time)" fname bname);
          emit (Printf.sprintf "    if %s[\"mass\"] > 0:" bname);
          emit
            (Printf.sprintf "        %s[\"vel\"][0] += (fx / %s[\"mass\"]) * dt"
               bname bname);
          emit
            (Printf.sprintf "        %s[\"vel\"][1] += (fy / %s[\"mass\"]) * dt"
               bname bname))
        target_names)
    forces;
  emit_blank ();

  (* update positions *)
  emit "    # update positions";
  List.iter
    (fun b ->
      emit
        (Printf.sprintf "    %s[\"pos\"][0] += %s[\"vel\"][0] * dt" b.name
           b.name);
      emit
        (Printf.sprintf "    %s[\"pos\"][1] += %s[\"vel\"][1] * dt" b.name
           b.name))
    dyn;
  emit_blank ();

  (* run block statements *)
  if r.body <> [] then begin
    emit "    # run block statements";
    List.iter (emit_stmt "    ") r.body;
    emit_blank ()
  end;

  (* draw *)
  emit "    # draw";
  emit "    screen.fill(BG_COLOUR)";
  List.iter
    (fun b ->
      let colour =
        match b.body_type with
        | Dynamic -> "DYNAMIC_COLOUR"
        | Static -> "STATIC_COLOUR"
      in
      emit
        (Printf.sprintf
           "    pygame.draw.circle(screen, %s, (int(%s[\"pos\"][0]), HEIGHT - \
            int(%s[\"pos\"][1])), int(%s[\"radius\"]))"
           colour b.name b.name b.name))
    bodies;
  emit_blank ();
  emit "    pygame.display.flip()";
  emit "    clock.tick(60)";
  emit_blank ();

  (* keep window open after simulation ends *)
  emit "# keep window open when done";
  emit "while True:";
  emit "    for event in pygame.event.get():";
  emit "        if event.type == pygame.QUIT:";
  emit "            pygame.quit()";
  emit "            sys.exit()"

(* -------------------------------------------------- *)
(* Main entry point                                   *)
(* -------------------------------------------------- *)

let generate (prog : program) : unit =
  Buffer.clear buf;
  emit_header prog.window;
  emit_globals prog.globals;
  emit "# ---- bodies ----";
  List.iter emit_body prog.bodies;
  emit "# ---- forces ----";
  let force_info = List.mapi emit_force prog.forces in
  emit_simulation prog.run prog.bodies force_info;
  let code = get_code () in
  write_output code;
  print_endline "output.py written to generated/output.py"

(* -------------------------------------------------- *)
(* Hardcoded test program                             *)
(* -------------------------------------------------- *)

let test_program : program =
  {
    window = { width = Float 800.0; height = Float 600.0 };
    globals = [];
    bodies =
      [
        {
          name = "moon";
          body_type = Dynamic;
          mass = Some (Float 1.0);
          pos = Tuple (Float 200.0, Float 100.0);
          vel = Some (Tuple (Float 50.0, Float 0.0));
          shape = Circle (Float 15.0);
        };
        {
          name = "earth";
          body_type = Static;
          mass = None;
          pos = Tuple (Float 400.0, Float 400.0);
          vel = None;
          shape = Circle (Float 40.0);
        };
      ];
    forces =
      [
        {
          lambda =
            Lambda
              ( "b1",
                "b2",
                Tuple
                  ( Float 0.0,
                    Unary
                      ( Neg,
                        Binary (Float 9.8, Mul, BodyField (Ident "b1", Mass)) )
                  ) );
          targets = Some [ "moon" ];
        };
      ];
    run = { steps = Float 3000.0; dt = Float 0.016; body = [] };
  }

let test_gravity : program =
  {
    window = { width = Float 800.0; height = Float 600.0 };
    globals = [];
    bodies =
      [
        {
          name = "ball";
          body_type = Dynamic;
          mass = Some (Float 1.0);
          pos = Tuple (Float 400.0, Float 50.0);
          vel = Some (Tuple (Float 0.0, Float 0.0));
          shape = Circle (Float 15.0);
        };
        {
          name = "floor";
          body_type = Static;
          mass = None;
          pos = Tuple (Float 400.0, Float 570.0);
          vel = None;
          shape = Circle (Float 10.0);
        };
      ];
    forces =
      [
        {
          lambda =
            Lambda
              ( "b1",
                "b2",
                Tuple
                  ( Float 0.0,
                    Unary
                      ( Neg,
                        Binary (Float 9.8, Mul, BodyField (Ident "b1", Mass)) )
                  ) );
          targets = Some [ "ball" ];
        };
      ];
    run = { steps = Float 3000.0; dt = Float 0.016; body = [] };
  }

let test_two_balls : program =
  {
    window = { width = Float 800.0; height = Float 600.0 };
    globals = [];
    bodies =
      [
        {
          name = "ball1";
          body_type = Dynamic;
          mass = Some (Float 1.0);
          pos = Tuple (Float 100.0, Float 300.0);
          vel = Some (Tuple (Float 80.0, Float 0.0));
          shape = Circle (Float 20.0);
        };
        {
          name = "ball2";
          body_type = Dynamic;
          mass = Some (Float 1.0);
          pos = Tuple (Float 700.0, Float 300.0);
          vel = Some (Tuple (Float 0.0, Float 0.0));
          shape = Circle (Float 20.0);
        };
      ];
    forces =
      [
        {
          lambda =
            Lambda
              ( "b1",
                "b2",
                Tuple
                  ( Float 0.0,
                    Unary
                      ( Neg,
                        Binary (Float 9.8, Mul, BodyField (Ident "b1", Mass)) )
                  ) );
          targets = None;
        };
      ];
    run = { steps = Float 3000.0; dt = Float 0.016; body = [] };
  }

let test_if_condition : program =
  {
    window = { width = Float 800.0; height = Float 600.0 };
    globals = [];
    bodies =
      [
        {
          name = "rocket";
          body_type = Dynamic;
          mass = Some (Float 1.0);
          pos = Tuple (Float 400.0, Float 500.0);
          vel = Some (Tuple (Float 0.0, Float 0.0));
          shape = Circle (Float 12.0);
        };
      ];
    forces =
      [
        {
          lambda =
            Lambda
              ( "b1",
                "b2",
                IfExpr
                  ( Binary (Ident "time", Lt, Float 2.0),
                    Tuple (Float 0.0, Float 50.0),
                    Tuple
                      ( Float 0.0,
                        Unary
                          ( Neg,
                            Binary (Float 9.8, Mul, BodyField (Ident "b1", Mass))
                          ) ) ) );
          targets = Some [ "rocket" ];
        };
      ];
    run = { steps = Float 5000.0; dt = Float 0.016; body = [] };
  }

let test_globals : program =
  {
    window = { width = Float 800.0; height = Float 600.0 };
    globals = [ Assign ("gravity", Float 9.8); Assign ("drag", Float 0.1) ];
    bodies =
      [
        {
          name = "planet";
          body_type = Dynamic;
          mass = Some (Float 2.0);
          pos = Tuple (Float 300.0, Float 100.0);
          vel = Some (Tuple (Float 30.0, Float 0.0));
          shape = Circle (Float 18.0);
        };
        {
          name = "sun";
          body_type = Static;
          mass = None;
          pos = Tuple (Float 400.0, Float 300.0);
          vel = None;
          shape = Circle (Float 35.0);
        };
      ];
    forces =
      [
        {
          lambda =
            Lambda
              ( "b1",
                "b2",
                Tuple
                  ( Float 0.0,
                    Unary
                      ( Neg,
                        Binary
                          (Ident "gravity", Mul, BodyField (Ident "b1", Mass))
                      ) ) );
          targets = Some [ "planet" ];
        };
      ];
    run = { steps = Float 3000.0; dt = Float 0.016; body = [] };
  }

(* Change this line to switch between tests *)
let () = generate test_two_balls
(* let () = generate test_program        *)
(* let () = generate test_gravity        *)
(* let () = generate test_if_condition   *)
(* let () = generate test_globals        *)
