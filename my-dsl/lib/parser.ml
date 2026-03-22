open Tokenizer
open Ast
open My_utils

exception ParseError of string

type pstate = { tokens : token array; mutable pos : int }

let make_parser toks = { tokens = Array.of_list toks; pos = 0 }

(* look n ahead without consuming; returns EOF if out of bounds *)
let peek_at ps n =
  let i = ps.pos + n in
  if i < Array.length ps.tokens then ps.tokens.(i)
  else { kind = EOF; text = ""; lit_val = "" }

let current ps = peek_at ps 0
let current_kind ps = (current ps).kind

(* consume and advance; never moves past EOF *)
let advance ps =
  let t = current ps in
  if t.kind <> EOF then ps.pos <- ps.pos + 1;
  t

let check ps k = current_kind ps = k

(* consume kind k or raise ParseError *)
let expect ps k =
  if check ps k then advance ps
  else
    raise
      (ParseError
         (Printf.sprintf "Expected %s got %s" (kind_to_string k)
            (kind_to_string (current_kind ps))))

(* consume IDENT and return its name or raise ParseError *)
let expect_ident ps =
  match current_kind ps with
  | IDENT n ->
      ignore (advance ps);
      n
  | _ -> raise (ParseError "Expected identifier")

(* --------------------------------------------------
   Expressions — HIS code from Parser branch
   Precedence: if → or → and → not → cmp → add → mul → unary → postfix → primary
   -------------------------------------------------- *)

let rec parse_expr ps = parse_if_expr ps (* entry point *)

and parse_if_expr ps =
  if check ps IF then begin
    ignore (advance ps);
    let cond = parse_or_expr ps in
    ignore (expect ps THEN);
    let then_e = parse_expr ps in
    ignore (expect ps ELSE);
    let else_e = parse_expr ps in
    IfExpr (cond, then_e, else_e)
  end
  else parse_or_expr ps

and parse_or_expr ps =
  let lhs = parse_and_expr ps in
  let rec loop acc =
    if check ps OR then (
      ignore (advance ps);
      loop (Logical (acc, Or, parse_and_expr ps)))
    else acc
  in
  loop lhs

and parse_and_expr ps =
  let lhs = parse_not_expr ps in
  let rec loop acc =
    if check ps AND then (
      ignore (advance ps);
      loop (Logical (acc, And, parse_not_expr ps)))
    else acc
  in
  loop lhs

and parse_not_expr ps =
  if check ps NOT then (
    ignore (advance ps);
    Not (parse_not_expr ps))
  else parse_cmp_expr ps

and parse_cmp_expr ps =
  let lhs = parse_add_expr ps in
  match current_kind ps with
  | GT ->
      ignore (advance ps);
      Binary (lhs, Gt, parse_add_expr ps)
  | LT ->
      ignore (advance ps);
      Binary (lhs, Lt, parse_add_expr ps)
  | GE ->
      ignore (advance ps);
      Binary (lhs, Ge, parse_add_expr ps)
  | LE ->
      ignore (advance ps);
      Binary (lhs, Le, parse_add_expr ps)
  | EQUALS ->
      ignore (advance ps);
      Binary (lhs, Eq, parse_add_expr ps)
  | NE ->
      ignore (advance ps);
      Binary (lhs, Ne, parse_add_expr ps)
  | _ -> lhs

and parse_add_expr ps =
  let lhs = parse_mul_expr ps in
  let rec loop acc =
    match current_kind ps with
    | PLUS ->
        ignore (advance ps);
        loop (Binary (acc, Add, parse_mul_expr ps))
    | MINUS ->
        ignore (advance ps);
        loop (Binary (acc, Sub, parse_mul_expr ps))
    | _ -> acc
  in
  loop lhs

and parse_mul_expr ps =
  let lhs = parse_unary_expr ps in
  let rec loop acc =
    match current_kind ps with
    | STAR ->
        ignore (advance ps);
        loop (Binary (acc, Mul, parse_unary_expr ps))
    | SLASH ->
        ignore (advance ps);
        loop (Binary (acc, Div, parse_unary_expr ps))
    | _ -> acc
  in
  loop lhs

and parse_unary_expr ps =
  match current_kind ps with
  | MINUS ->
      ignore (advance ps);
      Unary (Neg, parse_unary_expr ps)
  | PLUS ->
      ignore (advance ps);
      Unary (Posv, parse_unary_expr ps)
  | _ -> parse_postfix_expr ps

and parse_postfix_expr ps =
  let base = parse_primary ps in
  let rec loop acc =
    if check ps DOT then begin
      ignore (advance ps);
      let field = (advance ps).text in
      match field with
      | "pos" -> loop (BodyField (acc, Pos))
      | "vel" -> loop (BodyField (acc, Vel))
      | "mass" -> loop (BodyField (acc, Mass))
      | "x" -> loop (Component (acc, X))
      | "y" -> loop (Component (acc, Y))
      | other -> raise (ParseError (Printf.sprintf "Unknown field .%s" other))
    end
    else acc
  in
  loop base

and parse_primary ps =
  match current_kind ps with
  | FLOAT v ->
      ignore (advance ps);
      Float v
  | TIME ->
      ignore (advance ps);
      Ident "time"
  (* steps and dt are keywords but can appear as identifiers in expressions *)
  | STEPS ->
      ignore (advance ps);
      Ident "steps"
  | DT ->
      ignore (advance ps);
      Ident "dt"
  | IDENT name ->
      ignore (advance ps);
      Ident name
  | LPAREN ->
      if
        (match (peek_at ps 1).kind with IDENT _ -> true | _ -> false)
        && (peek_at ps 2).kind = RPAREN
        && (peek_at ps 3).kind = LBRACE
      then begin
        ignore (advance ps);
        let param = expect_ident ps in
        ignore (expect ps RPAREN);
        ignore (expect ps LBRACE);
        let body = parse_expr ps in
        ignore (expect ps RBRACE);
        Lambda (param, "time", body)
      end
      else begin
        ignore (advance ps);
        let e1 = parse_expr ps in
        if check ps COMMA then begin
          ignore (advance ps);
          let e2 = parse_expr ps in
          ignore (expect ps RPAREN);
          Tuple (e1, e2)
        end
        else begin
          ignore (expect ps RPAREN);
          e1
        end
      end
  | k ->
      raise
        (ParseError (Printf.sprintf "Unexpected token %s" (kind_to_string k)))

(* --------------------------------------------------
   Statements — YOUR code
   IDENT = expr  |  if expr { block }
   -------------------------------------------------- *)
let rec parse_stmt ps =
  match current_kind ps with
  | IF ->
      ignore (advance ps);
      let cond = parse_expr ps in
      ignore (expect ps LBRACE);
      let stmts = parse_block ps in
      ignore (expect ps RBRACE);
      If (cond, stmts)
  | IDENT name ->
      ignore (advance ps);
      ignore (expect ps ASSIGN);
      let e = parse_expr ps in
      Assign (name, e)
  | _ ->
      raise
        (ParseError
           (Printf.sprintf "Expected statement, got %s"
              (kind_to_string (current_kind ps))))

(* stmt* — parse until } or EOF *)
and parse_block ps =
  let rec loop acc =
    match current_kind ps with
    | RBRACE | EOF -> List.rev acc
    | _ ->
        let s = parse_stmt ps in
        loop (s :: acc)
  in
  loop []

(* --------------------------------------------------
   Declarations — YOUR code
   -------------------------------------------------- *)

(* circle(e) | box(e, e) *)
let parse_shape ps =
  match current_kind ps with
  | CIRCLE ->
      ignore (advance ps);
      ignore (expect ps LPAREN);
      let r = parse_expr ps in
      ignore (expect ps RPAREN);
      Circle r
  | BOX ->
      ignore (advance ps);
      ignore (expect ps LPAREN);
      let w = parse_expr ps in
      ignore (expect ps COMMA);
      let h = parse_expr ps in
      ignore (expect ps RPAREN);
      Rectangle (w, h)
  | _ ->
      raise
        (ParseError
           (Printf.sprintf "Expected shape (circle or box), got %s"
              (kind_to_string (current_kind ps))))

(* body NAME { prop* }
   Properties accepted in any order.
   Type inferred afterward:
     pos + shape only          -> Static
     mass + pos + vel + shape  -> Dynamic
     anything else             -> ParseError *)
let parse_body ps =
  ignore (expect ps BODY);
  let name = expect_ident ps in
  ignore (expect ps LBRACE);
  let mass_opt = ref None in
  let pos_opt = ref None in
  let vel_opt = ref None in
  let shape_opt = ref None in
  let rec collect () =
    match current_kind ps with
    | RBRACE | EOF -> ()
    | MASS ->
        ignore (advance ps);
        ignore (expect ps ASSIGN);
        mass_opt := Some (parse_expr ps);
        collect ()
    | POS ->
        ignore (advance ps);
        ignore (expect ps ASSIGN);
        pos_opt := Some (parse_expr ps);
        collect ()
    | VEL ->
        ignore (advance ps);
        ignore (expect ps ASSIGN);
        vel_opt := Some (parse_expr ps);
        collect ()
    | SHAPE ->
        ignore (advance ps);
        ignore (expect ps ASSIGN);
        shape_opt := Some (parse_shape ps);
        collect ()
    | _ ->
        raise
          (ParseError
             (Printf.sprintf "Unexpected token inside body block: %s"
                (kind_to_string (current_kind ps))))
  in
  collect ();
  ignore (expect ps RBRACE);
  let pos =
    match !pos_opt with
    | Some e -> e
    | None -> raise (ParseError (Printf.sprintf "Body '%s': missing pos" name))
  in
  let shape =
    match !shape_opt with
    | Some s -> s
    | None ->
        raise (ParseError (Printf.sprintf "Body '%s': missing shape" name))
  in
  let body_type, mass, vel =
    match (!mass_opt, !vel_opt) with
    | None, None -> (Static, None, None)
    | Some m, Some v -> (Dynamic, Some m, Some v)
    | Some _, None ->
        raise
          (ParseError
             (Printf.sprintf "Body '%s': has mass but missing vel" name))
    | None, Some _ ->
        raise
          (ParseError
             (Printf.sprintf "Body '%s': has vel but missing mass" name))
  in
  { name; body_type; mass; pos; vel; shape }

(* force { (param) { expr } [targets = (id, ...)] }
   Lambda is built automatically by parse_primary
   via lookahead: ( IDENT ) { → Lambda (param, "time", body)
   targets is string list option —
   comma separated identifiers inside parentheses *)
let parse_force ps =
  ignore (expect ps FORCE);
  ignore (expect ps LBRACE);
  let lambda = parse_expr ps in
  let targets =
    if check ps TARGETS then begin
      ignore (advance ps);
      ignore (expect ps ASSIGN);
      ignore (expect ps LPAREN);
      let first = expect_ident ps in
      let rec loop acc =
        if check ps COMMA then begin
          ignore (advance ps);
          loop (expect_ident ps :: acc)
        end
        else List.rev acc
      in
      let ids = loop [ first ] in
      ignore (expect ps RPAREN);
      Some ids
    end
    else None
  in
  ignore (expect ps RBRACE);
  { lambda; targets }

(* run { steps = e  dt = e }  then stmts until EOF *)
let parse_run ps =
  ignore (expect ps RUN);
  ignore (expect ps LBRACE);
  ignore (expect ps STEPS);
  ignore (expect ps ASSIGN);
  let steps = parse_expr ps in
  ignore (expect ps DT);
  ignore (expect ps ASSIGN);
  let dt = parse_expr ps in
  ignore (expect ps RBRACE);
  (* close the run { } block *)
  let body = parse_block ps in
  (* stmts continue until EOF *)
  { steps; dt; body }

(* window { width = e  height = e }
   optional — defaults to 800x600 if absent *)
let parse_window ps =
  match ((peek_at ps 0).kind, (peek_at ps 1).kind) with
  | FLOAT _, FLOAT _ ->
      let w = parse_expr ps in
      let h = parse_expr ps in
      { width = w; height = h }
  | _ -> { width = Float 800.0; height = Float 600.0 }

(* --------------------------------------------------
   Entry point
   [window]  body*  force*  run  EOF
   -------------------------------------------------- *)
let parse_program ps =
  let window = parse_window ps in
  (* global assignments — IDENT = expr before any body declarations *)
  let rec parse_globals acc =
    match current_kind ps with
    | IDENT _ when (peek_at ps 1).kind = ASSIGN ->
        let s = parse_stmt ps in
        parse_globals (s :: acc)
    | _ -> List.rev acc
  in
  let globals = parse_globals [] in
  let rec parse_bodies acc =
    if check ps BODY then parse_bodies (parse_body ps :: acc) else List.rev acc
  in
  let bodies = parse_bodies [] in
  let rec parse_forces acc =
    if check ps FORCE then parse_forces (parse_force ps :: acc)
    else List.rev acc
  in
  let forces = parse_forces [] in
  let run = parse_run ps in
  { window; globals; bodies; forces; run }

let parse source = source |> explode |> tokenize |> make_parser |> parse_program
