open Ast

let rec string_of_expr = function
  | Float v -> string_of_float v
  | Ident s -> s
  | Bool b -> string_of_bool b
  | Unary (Neg, e) -> "(-" ^ string_of_expr e ^ ")"
  | Unary (Posv, e) -> "(+" ^ string_of_expr e ^ ")"
  | Binary (l, op, r) ->
      let op_s =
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
      "(" ^ string_of_expr l ^ " " ^ op_s ^ " " ^ string_of_expr r ^ ")"
  | Logical (l, op, r) ->
      let op_s = match op with And -> "and" | Or -> "or" in
      "(" ^ string_of_expr l ^ " " ^ op_s ^ " " ^ string_of_expr r ^ ")"
  | Not e -> "(not " ^ string_of_expr e ^ ")"
  | Tuple (a, b) -> "(" ^ string_of_expr a ^ ", " ^ string_of_expr b ^ ")"
  | BodyField (e, f) ->
      let f_s = match f with Pos -> "pos" | Vel -> "vel" | Mass -> "mass" in
      string_of_expr e ^ "." ^ f_s
  | Component (e, c) ->
      let c_s = match c with X -> "x" | Y -> "y" in
      string_of_expr e ^ "." ^ c_s
  | IfExpr (c, t, e) ->
      "(if " ^ string_of_expr c ^ " then " ^ string_of_expr t ^ " else "
      ^ string_of_expr e ^ ")"
  | Lambda (p, _, b) -> "(" ^ p ^ ") { " ^ string_of_expr b ^ " }"

let string_of_shape = function
  | Circle e -> "circle(" ^ string_of_expr e ^ ")"
  | Rectangle (w, h) ->
      "box(" ^ string_of_expr w ^ ", " ^ string_of_expr h ^ ")"

let rec string_of_stmt indent s =
  let pad = String.make indent ' ' in
  match s with
  | Assign (n, e) -> pad ^ n ^ " = " ^ string_of_expr e
  | If (cond, blk) ->
      pad ^ "if " ^ string_of_expr cond ^ " {\n"
      ^ String.concat "\n" (List.map (string_of_stmt (indent + 2)) blk)
      ^ "\n" ^ pad ^ "}"

let print_program prog =
  Printf.printf "=== PROGRAM AST ===\n\n";

  Printf.printf "window: %s x %s\n\n"
    (string_of_expr prog.window.width)
    (string_of_expr prog.window.height);

  if prog.globals <> [] then begin
    Printf.printf "globals:\n";
    List.iter
      (fun s -> Printf.printf "  %s\n" (string_of_stmt 0 s))
      prog.globals;
    Printf.printf "\n"
  end;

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
  if prog.run.body <> [] then begin
    Printf.printf "  body:\n";
    List.iter (fun s -> Printf.printf "%s\n" (string_of_stmt 4 s)) prog.run.body
  end;
  Printf.printf "\n===================\n"
