(* Prints a syntax tree as a PhySim program. If the text is parsed again, the
   result is the same tree. *)

open Ast

let string_of_op = function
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

let quote s =
  let escape = function
    | '"' -> "\\\""
    | '\\' -> "\\\\"
    | '\n' -> "\\n"
    | '\t' -> "\\t"
    | c -> String.make 1 c
  in
  "\"" ^ String.concat "" (List.map escape (My_utils.explode s)) ^ "\""

let commas = String.concat ", "

(* Every operation gets brackets, so nobody has to know what binds tighter. *)
let rec string_of_expr = function
  | Float v -> My_utils.string_of_num v
  | Ident s -> s
  | Str s -> quote s
  | Bool b -> string_of_bool b
  | Unary (Neg, e) -> "(-" ^ string_of_expr e ^ ")"
  | Unary (Posv, e) -> "(+" ^ string_of_expr e ^ ")"
  | Not e -> "(not " ^ string_of_expr e ^ ")"
  | Binary (l, op, r) ->
      Printf.sprintf "(%s %s %s)" (string_of_expr l) (string_of_op op)
        (string_of_expr r)
  | Logical (l, op, r) ->
      let op = match op with And -> "and" | Or -> "or" in
      Printf.sprintf "(%s %s %s)" (string_of_expr l) op (string_of_expr r)
  | Tuple (a, b) ->
      Printf.sprintf "(%s, %s)" (string_of_expr a) (string_of_expr b)
  | BodyField (e, f) -> before_dot e ^ "." ^ Checker.field_name f
  | Component (e, X) -> before_dot e ^ ".x"
  | Component (e, Y) -> before_dot e ^ ".y"
  | PropAccess (e, prop) -> before_dot e ^ "." ^ prop
  | HasTag (e, tag) ->
      Printf.sprintf "%s.hastag(%s)" (before_dot e) (string_of_expr tag)
  | IfExpr (c, t, e) ->
      Printf.sprintf "(if %s then %s else %s)" (string_of_expr c)
        (string_of_expr t) (string_of_expr e)
  | Lambda (p, _, b) -> Printf.sprintf "(%s) { %s }" p (string_of_expr b)
  | Magnitude e -> "mag(" ^ string_of_expr e ^ ")"
  | PolarToRec e -> "polar_to_rec(" ^ string_of_expr e ^ ")"
  | RecToPolar e -> "rec_to_polar(" ^ string_of_expr e ^ ")"

(* "1.0.x" would be read as a wrong number, "(1.0).x" is not. *)
and before_dot e =
  match e with
  | Float _ | Str _ | Bool _ | Lambda _ -> "(" ^ string_of_expr e ^ ")"
  | _ -> string_of_expr e

let string_of_exprs es = "(" ^ commas (List.map string_of_expr es) ^ ")"

let string_of_shape = function
  | Circle e -> "circle(" ^ string_of_expr e ^ ")"
  | Rectangle (w, h) ->
      Printf.sprintf "box(%s, %s)" (string_of_expr w) (string_of_expr h)

let rec string_of_stmt indent s =
  let pad = String.make indent ' ' in
  let block blk =
    if blk = [] then "{ }"
    else
      let stmts = List.map (string_of_stmt (indent + 2)) blk in
      Printf.sprintf "{\n%s\n%s}" (String.concat "\n" stmts) pad
  in
  pad
  ^
  match s with
  | Assign (n, e) -> n ^ " = " ^ string_of_expr e
  | PropAssign (body, prop, e) ->
      Printf.sprintf "%s.%s = %s" (before_dot body) prop (string_of_expr e)
  | If (cond, blk, None) ->
      Printf.sprintf "if %s %s" (string_of_expr cond) (block blk)
  | If (cond, blk, Some else_blk) ->
      Printf.sprintf "if %s %s else %s" (string_of_expr cond) (block blk)
        (block else_blk)
  | Print es -> "print" ^ string_of_exprs es
  | ForEach (v, None, blk) -> Printf.sprintf "foreach (%s) %s" v (block blk)
  | ForEach (v, Some cond, blk) ->
      Printf.sprintf "foreach (%s, %s) %s" v (string_of_expr cond) (block blk)
  | Impulse (body, vector) -> "impulse" ^ string_of_exprs [ body; vector ]
  | OnCollision (a, b, blk) ->
      Printf.sprintf "oncollision(%s, %s) %s" a b (block blk)

let string_of_body b =
  let field name text = Printf.sprintf "  %s = %s" name text in
  let optional name = function
    | Some e -> [ field name (string_of_expr e) ]
    | None -> []
  in
  let lines =
    optional "mass" b.mass
    @ [ field "pos" (string_of_expr b.pos) ]
    @ optional "vel" b.vel
    @ [
        field "shape" (string_of_shape b.shape);
        field "restitution" (string_of_expr b.restitution);
        field "tags" (string_of_exprs b.tags);
      ]
    @ List.map (fun (name, e) -> field name (string_of_expr e)) b.properties
  in
  Printf.sprintf "body %s {\n%s\n}" b.name (String.concat "\n" lines)

let string_of_force f =
  let targets =
    match f.targets with
    | Some names -> Printf.sprintf "\n  targets = (%s)" (commas names)
    | None -> ""
  in
  let target_tags =
    match f.target_tags with
    | Some tags -> "\n  target_tags = " ^ string_of_exprs tags
    | None -> ""
  in
  Printf.sprintf "force {\n  %s%s%s\n}" (string_of_expr f.lambda) targets
    target_tags

let string_of_program prog =
  let window =
    Printf.sprintf "%s %s"
      (string_of_expr prog.window.width)
      (string_of_expr prog.window.height)
  in
  let run =
    Printf.sprintf "run {\n  steps = %s\n  dt = %s\n}"
      (string_of_expr prog.run.steps)
      (string_of_expr prog.run.dt)
  in
  (window :: List.map (string_of_stmt 0) prog.globals)
  @ List.map string_of_body prog.bodies
  @ List.map string_of_force prog.forces
  @ (run :: List.map (string_of_stmt 0) prog.run.body)
  |> List.map (fun part -> part ^ "\n")
  |> String.concat ""
