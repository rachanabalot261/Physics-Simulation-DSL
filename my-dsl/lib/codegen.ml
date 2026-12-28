(* -------------------------------------------------- *)
(* codegen.ml                                         *)
(* Translates PhySim AST into Python + Pygame code    *)
(* -------------------------------------------------- *)

open Ast

type options = {
  verlet : bool; (* a more exact step instead of semi-implicit Euler *)
  trails : bool; (* draw the way of each moving body *)
}

let default_options = { verlet = false; trails = false }

(* -------------------------------------------------- *)
(* Buffer                                             *)
(* -------------------------------------------------- *)

let buf = Buffer.create 2048
let emit line = Buffer.add_string buf (line ^ "\n")
let emit_blank () = Buffer.add_string buf "\n"
let get_code () = Buffer.contents buf

(* What is known at one place of the program: the types of all names, and in
   which line of the source an expression is written *)
type scope = {
  prog : program;
  env : (string, Checker.ty) Hashtbl.t;
  bodies : Checker.StringSet.t;
  line_of : expr -> int option;
}

(* Emit one line of Python that belongs to the expression [e]. The line number
   at its end is for messages at run time, see _report in runtime.py. *)
let emit_from scope e line =
  match scope.line_of e with
  | Some n -> emit (Printf.sprintf "%s  # line %d" line n)
  | None -> emit line

(* -------------------------------------------------- *)
(* Names and strings                                  *)
(* -------------------------------------------------- *)

(* Names without "_" in front that the generated program uses itself. A PhySim
   name that is equal to one of them gets a "_" in front. *)
let python_names =
  [
    "ArithmeticError";
    "ImportError";
    "ValueError";
    "abs";
    "any";
    "bool";
    "enumerate";
    "float";
    "frozenset";
    "int";
    "isinstance";
    "issubclass";
    "len";
    "list";
    "math";
    "max";
    "min";
    "print";
    "pygame";
    "range";
    "set";
    "sys";
    "traceback";
    "zip";
  ]

let py_name x = if List.mem x python_names then "_" ^ x else x

let py_string s =
  let escape = function
    | '"' -> "\\\""
    | '\\' -> "\\\\"
    | c when c < ' ' || c = '\127' -> Printf.sprintf "\\x%02x" (Char.code c)
    | c -> String.make 1 c
  in
  "\"" ^ String.concat "" (List.map escape (My_utils.explode s)) ^ "\""

(* -------------------------------------------------- *)
(* emit_expr                                          *)
(* -------------------------------------------------- *)

let is_vector scope e = Checker.infer scope.env scope.bodies e = Checker.TTuple

(* Vectors are lists in Python, so they need a function for each operation. All
   other operations get brackets, so the order never depends on Python. *)
let rec emit_expr scope e =
  let expr = emit_expr scope in
  let call f args =
    Printf.sprintf "%s(%s)" f (String.concat ", " (List.map expr args))
  in
  let infix l op r = Printf.sprintf "(%s %s %s)" (expr l) op (expr r) in
  match e with
  | Float v -> My_utils.string_of_num v
  | Str s -> py_string s
  | Bool true -> "True"
  | Bool false -> "False"
  | Ident name -> py_name name
  | Tuple (x, y) -> Printf.sprintf "[%s, %s]" (expr x) (expr y)
  (* ---------- UNARY ---------- *)
  | Unary (Posv, e) -> expr e
  | Unary (Neg, e) when is_vector scope e -> call "_negate" [ e ]
  | Unary (Neg, e) -> Printf.sprintf "(-%s)" (expr e)
  | Not e -> Printf.sprintf "(not %s)" (expr e)
  (* ---------- FUNCTIONS ---------- *)
  | Magnitude e -> call "_length" [ e ]
  | PolarToRec e -> call "_polar_to_rec" [ e ]
  | RecToPolar e -> call "_rec_to_polar" [ e ]
  (* ---------- BINARY ---------- *)
  | Binary (l, op, r) -> (
      match (op, is_vector scope l, is_vector scope r) with
      | Add, true, _ -> call "_add" [ l; r ]
      | Sub, true, _ -> call "_subtract" [ l; r ]
      | Mul, true, _ -> call "_scale" [ l; r ]
      | Mul, _, true -> call "_scale" [ r; l ]
      | Div, true, _ -> call "_divide" [ l; r ]
      (* not "**", which gives a complex number for the root of -1 *)
      | Pow, _, _ -> call "math.pow" [ l; r ]
      | Add, _, _ -> infix l "+" r
      | Sub, _, _ -> infix l "-" r
      | Mul, _, _ -> infix l "*" r
      | Div, _, _ -> infix l "/" r
      | Gt, _, _ -> infix l ">" r
      | Lt, _, _ -> infix l "<" r
      | Ge, _, _ -> infix l ">=" r
      | Le, _, _ -> infix l "<=" r
      | Eq, _, _ -> infix l "==" r
      | Ne, _, _ -> infix l "!=" r)
  | Logical (l, And, r) -> infix l "and" r
  | Logical (l, Or, r) -> infix l "or" r
  | IfExpr (cond, t, e) ->
      Printf.sprintf "(%s if %s else %s)" (expr t) (expr cond) (expr e)
  (* ---------- BODIES ---------- *)
  | BodyField (e, f) -> Printf.sprintf "%s.%s" (expr e) (Checker.field_name f)
  | PropAccess (e, prop) -> Printf.sprintf "%s.p_%s" (expr e) prop
  | HasTag (e, tag) -> Printf.sprintf "(%s in %s.tags)" (expr tag) (expr e)
  | Component (e, X) -> expr e ^ "[0]"
  | Component (e, Y) -> expr e ^ "[1]"
  | Lambda _ -> failwith "codegen: Lambda should not appear in emit_expr"

(* A value that is stored. A vector gets a copy of its own: after
   "old = ball.pos", [old] must stay where it is when the ball moves on. *)
let emit_stored scope e =
  match e with
  | Tuple _ -> emit_expr scope e
  | _ when is_vector scope e -> Printf.sprintf "list(%s)" (emit_expr scope e)
  | _ -> emit_expr scope e

(* -------------------------------------------------- *)
(* emit_header                                        *)
(* -------------------------------------------------- *)

let emit_header source =
  emit ("# Written by the PhySim compiler from " ^ py_string source);
  emit "# Needs pygame: python3 -m pip install pygame";
  Buffer.add_string buf Runtime.code;
  emit (Printf.sprintf "_source = %s" (py_string source));
  emit "time = 0.0";
  emit_blank ()

(* -------------------------------------------------- *)
(* emit_stmt and emit_globals                         *)
(* -------------------------------------------------- *)

let rec emit_stmt scope indent s =
  let expr = emit_expr scope in
  match s with
  | Assign (name, e) ->
      emit_from scope e
        (Printf.sprintf "%s%s = %s" indent (py_name name) (emit_stored scope e));
      let t = Checker.infer scope.env scope.bodies e in
      Checker.bind scope.env scope.prog name t
  | PropAssign (body, prop, e) ->
      emit_from scope e
        (Printf.sprintf "%s%s.p_%s = %s" indent (expr body) prop
           (emit_stored scope e))
  | If (cond, blk, else_blk) -> (
      emit_from scope cond (Printf.sprintf "%sif %s:" indent (expr cond));
      emit_block scope (indent ^ "    ") blk;
      match else_blk with
      | None -> ()
      | Some eb ->
          emit (indent ^ "else:");
          emit_block scope (indent ^ "    ") eb)
  | Print [] -> emit (indent ^ "print()")
  | Print (first :: _ as es) ->
      let args = List.map (fun e -> Printf.sprintf "_text(%s)" (expr e)) es in
      emit_from scope first
        (Printf.sprintf "%sprint(%s)" indent (String.concat ", " args))
  | ForEach (v, cond, blk) -> (
      let env = Hashtbl.copy scope.env in
      Checker.bind env scope.prog v Checker.TBody;
      let inner = { scope with env } in
      emit (Printf.sprintf "%sfor %s in _bodies:" indent (py_name v));
      match cond with
      | None -> emit_block inner (indent ^ "    ") blk
      | Some cond ->
          emit_from scope cond
            (Printf.sprintf "%s    if %s:" indent (emit_expr inner cond));
          emit_block inner (indent ^ "        ") blk)
  | Impulse (target, vector) ->
      emit_from scope vector
        (Printf.sprintf "%s_impulse(%s, %s)" indent (expr target) (expr vector))
  | OnCollision (v1, v2, blk) ->
      emit
        (Printf.sprintf "%sif frozenset((%s, %s)) in _collisions:" indent
           (py_name v1) (py_name v2));
      emit_block scope (indent ^ "    ") blk

(* variables of a block end with the block, as in the checker *)
and emit_block scope indent stmts =
  let inner = { scope with env = Hashtbl.copy scope.env } in
  if stmts = [] then emit (indent ^ "pass")
  else List.iter (emit_stmt inner indent) stmts

let emit_globals scope globals =
  if globals <> [] then begin
    emit "# ---- globals ----";
    List.iter (emit_stmt scope "") globals;
    emit_blank ()
  end

(* -------------------------------------------------- *)
(* emit_body                                          *)
(* -------------------------------------------------- *)

let palette =
  [|
    "(255, 196, 61)";
    "(86, 180, 255)";
    "(255, 107, 107)";
    "(94, 220, 150)";
    "(177, 140, 255)";
    "(255, 146, 64)";
    "(64, 214, 214)";
    "(255, 138, 200)";
    "(190, 226, 80)";
    "(226, 232, 240)";
  |]

(* Floors and walls are grey, all other bodies take the colours in turn. *)
let colours bodies =
  let next = ref (-1) in
  List.map
    (fun b ->
      match (b.shape, b.body_type) with
      | Rectangle _, Static -> "(110, 116, 130)"
      | _ ->
          incr next;
          palette.(!next mod Array.length palette))
    bodies

let emit_body scope colour (b : body) =
  let field name text = emit (Printf.sprintf "    %s=%s," name text) in
  let field_from name e =
    emit_from scope e (Printf.sprintf "    %s=%s," name (emit_stored scope e))
  in
  emit (Printf.sprintf "%s = _Body(" (py_name b.name));
  field "name" (py_string b.name);
  field "colour" colour;
  (match b.shape with
  | Circle r ->
      field "shape" "\"circle\"";
      field_from "radius" r
  | Rectangle (w, h) ->
      field "shape" "\"box\"";
      field_from "width" w;
      field_from "height" h);
  (match b.body_type with
  | Dynamic -> field "type" "\"dynamic\""
  | Static -> field "type" "\"static\"");
  field_from "mass" (Option.value b.mass ~default:(Float 0.0));
  field_from "pos" b.pos;
  field_from "vel" (Option.value b.vel ~default:(Tuple (Float 0.0, Float 0.0)));
  field_from "restitution" b.restitution;
  let tags = List.map (emit_expr scope) b.tags in
  field "tags" (Printf.sprintf "[%s]" (String.concat ", " tags));
  List.iter (fun (name, e) -> field_from ("p_" ^ name) e) b.properties;
  emit ")";
  emit_blank ()

let emit_bodies scope bodies =
  emit "# ---- bodies ----";
  List.iter2 (emit_body scope) (colours bodies) bodies;
  let names = List.map (fun b -> py_name b.name) bodies in
  emit (Printf.sprintf "_bodies = [%s]" (String.concat ", " names));
  emit "_dynamic = [_b for _b in _bodies if _b.type == \"dynamic\"]";
  emit_blank ()

(* -------------------------------------------------- *)
(* emit_force                                         *)
(* -------------------------------------------------- *)

let emit_force scope i f =
  let param, body_expr =
    match f.lambda with
    | Lambda (param, _, e) -> (param, e)
    | _ -> failwith "codegen: a force needs a lambda"
  in
  let env, bodies =
    Checker.force_scope scope.env scope.bodies scope.prog f param
  in
  let inner = { scope with env; bodies } in
  emit (Printf.sprintf "def _force_%d(%s, time):" i (py_name param));
  emit_from scope body_expr ("    return " ^ emit_expr inner body_expr);
  emit_blank ();

  (* the bodies it acts on: all, those it names, or those with one of its tags *)
  let is_dynamic name =
    List.exists
      (fun b -> b.name = name && b.body_type = Dynamic)
      scope.prog.bodies
  in
  let list_of texts = Printf.sprintf "[%s]" (String.concat ", " texts) in
  let named =
    Option.value f.targets ~default:[]
    |> List.filter is_dynamic |> List.map py_name |> list_of
  in
  let targets =
    match (f.targets, f.target_tags) with
    | None, None -> "_dynamic"
    | _, None -> named
    | _, Some tags ->
        Printf.sprintf
          "[_b for _b in _dynamic if _b in %s or any(_t in _b.tags for _t in \
           %s)]"
          named
          (list_of (List.map (emit_expr scope) tags))
  in
  emit (Printf.sprintf "_forces.append((_force_%d, %s))" i targets);
  emit_blank ()

let emit_forces scope forces =
  emit "# ---- forces ----";
  emit "_forces = []";
  emit_blank ();
  List.iteri (emit_force scope) forces

(* -------------------------------------------------- *)
(* emit_simulation: the main loop                     *)
(* -------------------------------------------------- *)

let emit_simulation scope options (window : window) (r : run) =
  let pixels = function
    | Float v -> string_of_int (int_of_float v)
    | _ -> "0"
  in
  emit "# ---- simulation loop ----";
  emit (Printf.sprintf "dt = %s" (emit_expr scope r.dt));
  emit
    (Printf.sprintf "_screen, _font = _open_window(%s, %s)"
       (pixels window.width) (pixels window.height));
  emit "_clock = pygame.time.Clock()";
  if options.verlet then emit "_accelerate(_dynamic, _forces, time)";
  emit
    (Printf.sprintf "for _step in range(1, int(%s) + 1):"
       (emit_expr scope r.steps));
  emit "    time = _step * dt";
  emit "    _check_window()";
  if options.verlet then begin
    (* velocity Verlet: one half of the change of velocity comes from the
       forces before the move, the other half from those after it *)
    emit "    _change_velocities(_dynamic, dt / 2)";
    emit "    _move(_dynamic, dt)";
    emit "    _accelerate(_dynamic, _forces, time)";
    emit "    _change_velocities(_dynamic, dt / 2)"
  end
  else begin
    (* semi-implicit Euler: the bodies move with their new velocities *)
    emit "    _accelerate(_dynamic, _forces, time)";
    emit "    _change_velocities(_dynamic, dt)";
    emit "    _move(_dynamic, dt)"
  end;
  emit "    _collisions = _collide(_bodies, dt)";
  if r.body <> [] then begin
    emit "    # run block";
    emit_block scope "    " r.body
  end;
  emit
    (Printf.sprintf "    _show(_screen, _font, _bodies, time, trails=%s)"
       (if options.trails then "True" else "False"));
  emit "    _clock.tick(min(1000.0, 1 / dt))";
  emit_blank ();

  (* keep window open after simulation ends *)
  emit "# keep window open when done";
  emit "while True:";
  emit "    _check_window()";
  emit "    _clock.tick(30)"

(* -------------------------------------------------- *)
(* Main entry point                                   *)
(* -------------------------------------------------- *)

(* [source] is the name of the PhySim file, for messages at run time *)
let generate ?(options = default_options) ?(line_of = fun _ -> None) ~source
    (prog : program) : string =
  Buffer.clear buf;
  let env = Checker.declared_types prog in
  let scope = { prog; env; bodies = Checker.get_body_set prog; line_of } in
  emit_header source;
  emit_globals scope prog.globals;
  emit_bodies scope prog.bodies;
  emit_forces scope prog.forces;
  Hashtbl.replace env "time" Checker.TNum;
  Hashtbl.replace env "dt" Checker.TNum;
  emit_simulation scope options prog.window prog.run;
  get_code ()
