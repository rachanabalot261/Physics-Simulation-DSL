open Ast

let rec string_of_expr = function
  | Float v -> string_of_float v
  | Ident s -> s
  | Str s -> "\"" ^ s ^ "\""
  | Bool b -> string_of_bool b
  | Unary (Neg, e) -> "(-" ^ string_of_expr e ^ ")"
  | Unary (Posv, e) -> "(+" ^ string_of_expr e ^ ")"
  | Not e -> "not " ^ string_of_expr e
  | Binary (l, op, r) ->
      let op_s =
        match op with
        | Add -> "+"
        | Sub -> "-"
        | Mul -> "*"
        | Div -> "/"
        | Pow -> "^"
        | Gt -> ">"
        | Lt -> "<"
        | Ge -> ">="
        | Le -> "<="
        | Eq -> "=="
        | Ne -> "!="
      in
      "(" ^ string_of_expr l ^ " " ^ op_s ^ " " ^ string_of_expr r ^ ")"
  | Logical (l, op, r) ->
      let op_s = match op with And -> "and" | Or -> "or" in
      "(" ^ string_of_expr l ^ " " ^ op_s ^ " " ^ string_of_expr r ^ ")"
  | Tuple (a, b) -> "(" ^ string_of_expr a ^ ", " ^ string_of_expr b ^ ")"
  | BodyField (e, f) ->
      let f_s =
        match f with
        | Pos -> "pos"
        | Vel -> "vel"
        | Mass -> "mass"
        | Radius -> "radius"
        | Width -> "width"
        | Height -> "height"
        | Force -> "force"
        | Acceleration -> "accel"
      in
      string_of_expr e ^ "." ^ f_s
  | Component (e, c) ->
      let c_s = match c with X -> "x" | Y -> "y" in
      string_of_expr e ^ "." ^ c_s
  | IfExpr (c, t, e) ->
      "(if " ^ string_of_expr c ^ " then " ^ string_of_expr t ^ " else "
      ^ string_of_expr e ^ ")"
  | Lambda (p, _, b) -> "(" ^ p ^ ") { " ^ string_of_expr b ^ " }"
  | Magnitude e -> "mag(" ^ string_of_expr e ^ ")"
  | PolarToRec e -> "polar_to_rec(" ^ string_of_expr e ^ ")"
  | RecToPolar e -> "rec_to_polar(" ^ string_of_expr e ^ ")"
  | HasTag (e, tag) -> string_of_expr e ^ ".has_tag(" ^ string_of_expr tag ^ ")"
  | PropAccess (e, prop) -> string_of_expr e ^ "." ^ prop

let string_of_shape = function
  | Circle e -> "circle(" ^ string_of_expr e ^ ")"
  | Rectangle (w, h) ->
      "box(" ^ string_of_expr w ^ ", " ^ string_of_expr h ^ ")"

let rec string_of_stmt indent s =
  let pad = String.make indent ' ' in
  match s with
  | Assign (n, e) -> pad ^ n ^ " = " ^ string_of_expr e
  | If (cond, blk, else_opt) -> (
      let base =
        pad ^ "if " ^ string_of_expr cond ^ " {\n"
        ^ String.concat "\n" (List.map (string_of_stmt (indent + 2)) blk)
        ^ "\n" ^ pad ^ "}"
      in
      match else_opt with
      | Some eb ->
          base ^ " else {\n"
          ^ String.concat "\n" (List.map (string_of_stmt (indent + 2)) eb)
          ^ "\n" ^ pad ^ "}"
      | None -> base)
  | Print es ->
      pad ^ "print(" ^ String.concat ", " (List.map string_of_expr es) ^ ")"
  | ForEach (v, t_opt, blk) ->
      let t_s =
        match t_opt with Some t -> "(" ^ string_of_expr t ^ ") " | None -> ""
      in
      pad ^ "foreach " ^ v ^ " " ^ t_s ^ "{\n"
      ^ String.concat "\n" (List.map (string_of_stmt (indent + 2)) blk)
      ^ "\n" ^ pad ^ "}"
  | Impulse (e1, e2) ->
      pad ^ "impulse(" ^ string_of_expr e1 ^ ", " ^ string_of_expr e2 ^ ")"
  | OnCollision (id1, id2, cond_opt, blk) ->
      let cond_s =
        match cond_opt with
        | Some e -> " (" ^ string_of_expr e ^ ")"
        | None -> ""
      in
      pad ^ "oncollision " ^ id1 ^ ", " ^ id2 ^ cond_s ^ " {\n"
      ^ String.concat "\n" (List.map (string_of_stmt (indent + 2)) blk)
      ^ "\n" ^ pad ^ "}"
  | PropAssign (body_expr, prop, rhs) ->
      pad ^ string_of_expr body_expr ^ "." ^ prop ^ " = " ^ string_of_expr rhs

let print_program prog =
  Printf.printf "=== PROGRAM AST ===\n\n";
  Printf.printf "window: %s x %s\n\n"
    (string_of_expr prog.window.width)
    (string_of_expr prog.window.height);
  if prog.globals <> [] then (
    Printf.printf "globals:\n";
    List.iter
      (fun s -> Printf.printf "  %s\n" (string_of_stmt 0 s))
      prog.globals;
    Printf.printf "\n");
  List.iter
    (fun b ->
      Printf.printf "body '%s' [%s]\n" b.name
        (match b.body_type with Dynamic -> "Dynamic" | Static -> "Static");
      Printf.printf "  pos   = %s\n" (string_of_expr b.pos);
      (match b.mass with
      | Some m -> Printf.printf "  mass  = %s\n" (string_of_expr m)
      | None -> ());
      (match b.vel with
      | Some v -> Printf.printf "  vel   = %s\n" (string_of_expr v)
      | None -> ());
      Printf.printf "  shape = %s\n\n" (string_of_shape b.shape))
    prog.bodies;
  List.iter
    (fun f ->
      Printf.printf "force:\n";
      Printf.printf "  lambda  = %s\n" (string_of_expr f.lambda);
      (match f.targets with
      | None -> Printf.printf "  targets = all\n"
      | Some ids -> Printf.printf "  targets = (%s)\n" (String.concat ", " ids));
      Printf.printf "\n")
    prog.forces;
  Printf.printf "run:\n";
  Printf.printf "  steps = %s\n" (string_of_expr prog.run.steps);
  Printf.printf "  dt    = %s\n" (string_of_expr prog.run.dt);
  if prog.run.body <> [] then (
    Printf.printf "  body:\n";
    List.iter (fun s -> Printf.printf "%s\n" (string_of_stmt 4 s)) prog.run.body);
  Printf.printf "\n===================\n"
