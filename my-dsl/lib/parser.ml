open Tokenizer
open Ast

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

let context_snippet ps =
  let start = max 0 (ps.pos - 2) in
  let stop = min (Array.length ps.tokens - 1) (ps.pos + 2) in

  let parts =
    List.init
      (stop - start + 1)
      (fun i ->
        let idx = start + i in
        let tok = ps.tokens.(idx) in
        if idx = ps.pos then Printf.sprintf "[>> %s <<]" tok.text else tok.text)
  in
  String.concat " " parts

(* consume kind k or raise ParseError *)
let expect ps k =
  if check ps k then advance ps
  else
    let t = current ps in
    let ctx = context_snippet ps in
    raise
      (ParseError
         (Printf.sprintf
            "Syntax Error: Expected '%s' but found '%s' (text: \"%s\")\n\
             Context: %s"
            (kind_to_string k) (kind_to_string t.kind) t.text ctx))

let expect_ident ps =
  match current_kind ps with
  | IDENT n ->
      ignore (advance ps);
      n
  | _ ->
      let t = current ps in
      raise
        (ParseError
           (Printf.sprintf
              "Naming Error: Expected a name/identifier here, but got '%s'. \
               Did you use a reserved keyword as a name?"
              (kind_to_string t.kind)))

let explode s =
  let rec exp i acc = if i < 0 then acc else exp (i - 1) (s.[i] :: acc) in
  exp (String.length s - 1) []

(* --------------------------------------------------
   Expressions
   -------------------------------------------------- *)

let rec parse_expr ps = parse_if_expr ps

and parse_if_expr ps =
  if check ps IF then (
    ignore (advance ps);
    let c = parse_or_expr ps in
    ignore (expect ps THEN);
    let t = parse_expr ps in
    ignore (expect ps ELSE);
    IfExpr (c, t, parse_expr ps))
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
  let lhs = parse_pow_expr ps in
  let rec loop acc =
    match current_kind ps with
    | STAR ->
        ignore (advance ps);
        loop (Binary (acc, Mul, parse_pow_expr ps))
    | SLASH ->
        ignore (advance ps);
        loop (Binary (acc, Div, parse_pow_expr ps))
    | _ -> acc
  in
  loop lhs

and parse_pow_expr ps =
  let lhs = parse_unary_expr ps in
  if check ps POW then (
    ignore (advance ps);
    Binary (lhs, Pow, parse_pow_expr ps))
  else lhs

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
    if check ps DOT then (
      ignore (advance ps);
      let t = advance ps in
      let f = t.text in
      match f with
      (* Hardcoded Physics Fields (Map to BodyField) *)
      | "pos" -> loop (BodyField (acc, Pos))
      | "vel" -> loop (BodyField (acc, Vel))
      | "mass" -> loop (BodyField (acc, Mass))
      | "radius" -> loop (BodyField (acc, Radius))
      | "width" -> loop (BodyField (acc, Width))
      | "height" -> loop (BodyField (acc, Height))
      | "accel" -> loop (BodyField (acc, Acceleration))
      | "force" -> loop (BodyField (acc, Force))
      (* Hardcoded Vector Components (Map to Component) *)
      | "x" -> loop (Component (acc, X))
      | "y" -> loop (Component (acc, Y))
      | "hastag" ->
          ignore (expect ps LPAREN);
          let tag_expr = parse_expr ps in
          ignore (expect ps RPAREN);
          loop (HasTag (acc, tag_expr))
      (* Anything else is a Generic Property Access *)
      | _ -> loop (PropAccess (acc, f)))
    else acc
  in
  loop base

and parse_primary ps =
  match current_kind ps with
  | FLOAT v ->
      ignore (advance ps);
      Float v
  | BOOL b ->
      ignore (advance ps);
      Bool b
  | STRING s ->
      ignore (advance ps);
      Str s
  | TIME ->
      ignore (advance ps);
      Ident "time"
  | STEPS ->
      ignore (advance ps);
      Ident "steps"
  | DT ->
      ignore (advance ps);
      Ident "dt"
  | MAGNITUDE ->
      ignore (advance ps);
      ignore (expect ps LPAREN);
      let e = parse_expr ps in
      ignore (expect ps RPAREN);
      Magnitude e
  | POLAR_TO_REC ->
      ignore (advance ps);
      ignore (expect ps LPAREN);
      let r = parse_expr ps in
      let arg =
        if check ps COMMA then (
          ignore (advance ps);
          let th = parse_expr ps in
          Tuple (r, th))
        else r
      in
      ignore (expect ps RPAREN);
      PolarToRec arg
  | REC_TO_POLAR ->
      ignore (advance ps);
      ignore (expect ps LPAREN);
      let x = parse_expr ps in
      let arg =
        if check ps COMMA then (
          ignore (advance ps);
          let y = parse_expr ps in
          Tuple (x, y))
        else x
      in
      ignore (expect ps RPAREN);
      RecToPolar arg
  | IDENT n ->
      ignore (advance ps);
      Ident n
  | LPAREN ->
      if
        (match (peek_at ps 1).kind with IDENT _ -> true | _ -> false)
        && (peek_at ps 2).kind = RPAREN
        && (peek_at ps 3).kind = LBRACE
      then (
        ignore (advance ps);
        let p = expect_ident ps in
        ignore (expect ps RPAREN);
        ignore (expect ps LBRACE);
        let b = parse_expr ps in
        ignore (expect ps RBRACE);
        Lambda (p, "time", b))
      else (
        ignore (advance ps);
        let e1 = parse_expr ps in
        if check ps COMMA then (
          ignore (advance ps);
          let e2 = parse_expr ps in
          ignore (expect ps RPAREN);
          Tuple (e1, e2))
        else (
          ignore (expect ps RPAREN);
          e1))
  | _ ->
      let t = current ps in
      raise
        (ParseError
           (Printf.sprintf
              "Expression Error: I don't know what to do with '%s' inside this \
               expression. Did you forget an operator (+, -, *) or leave a \
               parenthesis open?"
              t.text))

(* Helpers *)
let parse_expr_list ps =
  ignore (expect ps LPAREN);
  let rec loop acc =
    match current_kind ps with
    | RPAREN -> List.rev acc
    | _ ->
        let e = parse_expr ps in
        if check ps COMMA then (
          ignore (advance ps);
          loop (e :: acc))
        else List.rev (e :: acc)
  in
  let res = loop [] in
  ignore (expect ps RPAREN);
  res

let parse_string_list ps =
  ignore (expect ps LPAREN);
  let rec loop acc =
    match current_kind ps with
    | IDENT s ->
        ignore (advance ps);
        if check ps COMMA then (
          ignore (advance ps);
          loop (s :: acc))
        else List.rev (s :: acc)
    | RPAREN -> List.rev acc
    | _ ->
        let t = current ps in
        raise
          (ParseError
             (Printf.sprintf
                "List Error: I found '%s' but was expecting a name \
                 (identifier) or a comma in this list."
                t.text))
  in
  let res = loop [] in
  ignore (expect ps RPAREN);
  res

(* --------------------------------------------------
   Statements
   -------------------------------------------------- *)

let rec parse_stmt ps =
  match current_kind ps with
  | IF ->
      ignore (advance ps);
      let c = parse_expr ps in
      ignore (expect ps LBRACE);
      let t = parse_block ps in
      ignore (expect ps RBRACE);
      let e =
        if check ps ELSE then (
          ignore (advance ps);
          ignore (expect ps LBRACE);
          let b = parse_block ps in
          ignore (expect ps RBRACE);
          Some b)
        else None
      in
      If (c, t, e)
  | PRINT ->
      ignore (advance ps);
      Print (parse_expr_list ps)
  | FOREACH ->
      ignore (advance ps);
      ignore (expect ps LPAREN);
      (* Start of the argument list *)
      let v = expect_ident ps in
      let tag =
        if check ps COMMA then (
          ignore (advance ps);
          Some (parse_expr ps))
        else None
      in
      ignore (expect ps RPAREN);
      ignore (expect ps LBRACE);
      let b = parse_block ps in
      ignore (expect ps RBRACE);
      ForEach (v, tag, b)
  | IMPULSE ->
      ignore (advance ps);
      ignore (expect ps LPAREN);
      let e1 = parse_expr ps in
      ignore (expect ps COMMA);
      let e2 = parse_expr ps in
      ignore (expect ps RPAREN);
      Impulse (e1, e2)
  | ONCOLLISION ->
      ignore (advance ps);
      ignore (expect ps LPAREN);
      let v1 = expect_ident ps in
      ignore (expect ps COMMA);
      let v2 = expect_ident ps in
      ignore (expect ps RPAREN);
      ignore (expect ps LBRACE);
      let b = parse_block ps in
      ignore (expect ps RBRACE);
      OnCollision (v1, v2, b)
  | IDENT n ->
      ignore (advance ps);
      if check ps DOT then begin
        ignore (advance ps);
        (* Property name may tokenize as a keyword (vel, pos, etc.) — read raw text *)
        let prop = (advance ps).text in
        ignore (expect ps ASSIGN);
        PropAssign (Ident n, prop, parse_expr ps)
      end
      else begin
        ignore (expect ps ASSIGN);
        Assign (n, parse_expr ps)
      end
  | _ ->
      let t = current ps in
      raise
        (ParseError
           (Printf.sprintf
              "Statement Error: I encountered '%s' but was expecting a command \
               like 'if', 'print', 'foreach', or a variable assignment."
              t.text))

and parse_block ps =
  let rec loop acc =
    match current_kind ps with
    | RBRACE | EOF -> List.rev acc
    | _ -> loop (parse_stmt ps :: acc)
  in
  loop []

(* --------------------------------------------------
   Declarations
   -------------------------------------------------- *)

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
  | _ -> raise (ParseError "shape")

let parse_body ps =
  ignore (expect ps BODY);
  let n = expect_ident ps in
  ignore (expect ps LBRACE);
  let m, p, v, s = (ref None, ref None, ref None, ref None) in
  let rt, tg, pr = (ref (Float 1.0), ref [], ref []) in
  let rec collect () =
    match current_kind ps with
    | RBRACE | EOF -> ()
    | MASS ->
        ignore (advance ps);
        ignore (expect ps ASSIGN);
        m := Some (parse_expr ps);
        collect ()
    | POS ->
        ignore (advance ps);
        ignore (expect ps ASSIGN);
        p := Some (parse_expr ps);
        collect ()
    | VEL ->
        ignore (advance ps);
        ignore (expect ps ASSIGN);
        v := Some (parse_expr ps);
        collect ()
    | SHAPE ->
        ignore (advance ps);
        ignore (expect ps ASSIGN);
        s := Some (parse_shape ps);
        collect ()
    | RESTITUTION ->
        ignore (advance ps);
        ignore (expect ps ASSIGN);
        rt := parse_expr ps;
        collect ()
    | TAGS ->
        ignore (advance ps);
        ignore (expect ps ASSIGN);
        tg := parse_expr_list ps;
        collect ()
    | IDENT x ->
        ignore (advance ps);
        ignore (expect ps ASSIGN);
        pr := (x, parse_expr ps) :: !pr;
        collect ()
    | _ ->
        let t = current ps in
        raise
          (ParseError
             (Printf.sprintf
                "Body Definition Error: '%s' is not a valid property for body \
                 '%s'. Valid fields are: mass, pos, vel, shape, restitution, \
                 and tags."
                t.text n))
  in
  collect ();
  ignore (expect ps RBRACE);

  (* 1. Safely extract Position and Shape *)
  let p_val =
    match !p with
    | Some x -> x
    | None -> raise (ParseError "Body missing position")
  in
  let s_val =
    match !s with
    | Some x -> x
    | None -> raise (ParseError "Body missing shape")
  in

  (* 2. Physics Validation (Fixes Tests 22 & 23) *)
  (* Error if velocity exists but mass doesn't *)
  if Option.is_some !v && Option.is_none !m then
    raise (ParseError "Velocity defined without mass");

  (* Error if mass exists but velocity doesn't *)
  if Option.is_some !m && Option.is_none !v then
    raise (ParseError "Mass defined without velocity");

  (* 3. Determine Body Type: A body is Dynamic ONLY if mass/vel were provided *)
  let is_dynamic = Option.is_some !m && Option.is_some !v in

  (* If it's static, mass and vel should stay None to satisfy body_static test *)
  let final_m = if is_dynamic then !m else None in
  let final_v = if is_dynamic then !v else None in

  {
    name = n;
    body_type = (if is_dynamic then Dynamic else Static);
    mass = final_m;
    pos = p_val;
    vel = final_v;
    shape = s_val;
    restitution = !rt;
    tags = !tg;
    properties = List.rev !pr;
  }

let parse_force ps =
  ignore (expect ps FORCE);
  ignore (expect ps LBRACE);
  let l = parse_expr ps in
  let t =
    if check ps TARGETS then (
      ignore (advance ps);
      ignore (expect ps ASSIGN);
      Some (parse_string_list ps))
    else None
  in
  let tt =
    if check ps TARGET_TAGS then (
      ignore (advance ps);
      ignore (expect ps ASSIGN);
      Some (parse_expr_list ps))
    else None
  in
  ignore (expect ps RBRACE);
  { lambda = l; targets = t; target_tags = tt }

let parse_run ps =
  ignore (expect ps RUN);
  ignore (expect ps LBRACE);
  ignore (expect ps STEPS);
  ignore (expect ps ASSIGN);
  let s = parse_expr ps in
  ignore (expect ps DT);
  ignore (expect ps ASSIGN);
  let d = parse_expr ps in
  ignore (expect ps RBRACE);
  let b = parse_block ps in
  { steps = s; dt = d; body = b }

let parse_window ps =
  match ((peek_at ps 0).kind, (peek_at ps 1).kind) with
  | FLOAT _, FLOAT _ ->
      let w = parse_expr ps in
      let h = parse_expr ps in
      { width = w; height = h }
  | _ -> { width = Float 800.0; height = Float 600.0 }

let parse_program ps =
  let window = parse_window ps in

  (* Improved global parser: only triggers if it sees IDENT followed by '=' *)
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
