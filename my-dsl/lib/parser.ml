open Tokenizer
open Ast
open My_utils

(* A syntax error is always about the current token: whoever catches it finds
   the place in the parser state. *)
exception ParseError of string

type pstate = {
  tokens : token array;
  mutable pos : int;
  mutable depth : int; (* brackets, blocks and prefix operators still open *)
  mutable in_condition : bool; (* between 'if' and '{' of a statement *)
  mutable exprs : (expr * Place.t) list; (* where each expression is written *)
  mutable warnings : (Place.t * string) list;
}

let make_parser toks =
  {
    tokens = Array.of_list toks;
    pos = 0;
    depth = 0;
    in_condition = false;
    exprs = [];
    warnings = [];
  }

(* look n ahead without consuming; returns EOF if out of bounds *)
let peek_at ps n =
  let last = Array.length ps.tokens - 1 in
  ps.tokens.(min (ps.pos + n) last)

let current ps = peek_at ps 0
let current_kind ps = (current ps).kind
let fail msg = raise (ParseError msg)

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
    fail
      (Printf.sprintf "Expected '%s' but found %s." (spelling k)
         (found (current ps)))

let is_keyword t =
  match t.kind with STRING _ -> false | _ -> List.mem_assoc t.text keywords

let expect_ident ps =
  match current_kind ps with
  | IDENT n ->
      ignore (advance ps);
      n
  | _ ->
      let t = current ps in
      let reserved =
        if is_keyword t then
          " This word is part of the language and can't be a name."
        else ""
      in
      fail (Printf.sprintf "Expected a name but found %s.%s" (found t) reserved)

(* the word behind a dot; it may be a keyword (vel, pos, etc.) *)
let expect_field ps =
  let t = current ps in
  match t.kind with
  | IDENT _ -> (advance ps).text
  | _ when is_keyword t -> (advance ps).text
  | _ ->
      fail
        (Printf.sprintf
           "Expected a field (such as pos) or a property after '.', but found \
            %s."
           (found t))

(* Parse one level deeper. The limit keeps the stack small, here and later in
   Python, which allows 200 nested brackets and 20 nested loops. *)
let deeper ps limit parse =
  if ps.depth >= limit then fail "This is nested too deeply.";
  ps.depth <- ps.depth + 1;
  let result = parse ps in
  ps.depth <- ps.depth - 1;
  result

let max_expr_depth = 90
let max_block_depth = 15

(* Remember that [e] is written from the token [first] up to the last token
   read, or only where it starts if it fills several lines. *)
let mark ps first e =
  let a = first.place and b = ps.tokens.(ps.pos - 1).place in
  let len = if a.line = b.line then b.col + b.len - a.col else a.len in
  ps.exprs <- (e, { a with len }) :: ps.exprs;
  e

(* --------------------------------------------------
   Expressions
   -------------------------------------------------- *)

let rec parse_expr ps = deeper ps max_expr_depth parse_if_expr

and parse_if_expr ps =
  if check ps IF then (
    let first = advance ps in
    let c = parse_or_expr ps in
    ignore (expect ps THEN);
    let t = parse_expr ps in
    ignore (expect ps ELSE);
    let e = parse_expr ps in
    mark ps first (IfExpr (c, t, e)))
  else parse_or_expr ps

and parse_or_expr ps =
  let first = current ps in
  let lhs = parse_and_expr ps in
  let rec loop acc =
    if check ps OR then (
      ignore (advance ps);
      let rhs = parse_and_expr ps in
      loop (mark ps first (Logical (acc, Or, rhs))))
    else acc
  in
  loop lhs

and parse_and_expr ps =
  let first = current ps in
  let lhs = parse_not_expr ps in
  let rec loop acc =
    if check ps AND then (
      ignore (advance ps);
      let rhs = parse_not_expr ps in
      loop (mark ps first (Logical (acc, And, rhs))))
    else acc
  in
  loop lhs

and parse_not_expr ps =
  if check ps NOT then
    let first = advance ps in
    let e = deeper ps max_expr_depth parse_not_expr in
    mark ps first (Not e)
  else parse_cmp_expr ps

and parse_cmp_expr ps =
  let first = current ps in
  let lhs = parse_add_expr ps in
  let compare_with op =
    ignore (advance ps);
    let rhs = parse_add_expr ps in
    mark ps first (Binary (lhs, op, rhs))
  in
  match current_kind ps with
  | GT -> compare_with Gt
  | LT -> compare_with Lt
  | GE -> compare_with Ge
  | LE -> compare_with Le
  | EQUALS -> compare_with Eq
  | NE -> compare_with Ne
  | ASSIGN ->
      fail "'=' can't follow a value. To compare two values, write '=='."
  | _ -> lhs

and parse_add_expr ps =
  let first = current ps in
  let lhs = parse_mul_expr ps in
  let rec loop acc =
    let add op =
      ignore (advance ps);
      let rhs = parse_mul_expr ps in
      loop (mark ps first (Binary (acc, op, rhs)))
    in
    match current_kind ps with PLUS -> add Add | MINUS -> add Sub | _ -> acc
  in
  loop lhs

and parse_mul_expr ps =
  let first = current ps in
  let lhs = parse_pow_expr ps in
  let rec loop acc =
    let multiply op =
      ignore (advance ps);
      let rhs = parse_pow_expr ps in
      loop (mark ps first (Binary (acc, op, rhs)))
    in
    match current_kind ps with
    | STAR -> multiply Mul
    | SLASH -> multiply Div
    | _ -> acc
  in
  loop lhs

and parse_pow_expr ps =
  let first = current ps in
  let lhs = parse_unary_expr ps in
  if check ps POW then (
    ignore (advance ps);
    let rhs = deeper ps max_expr_depth parse_pow_expr in
    mark ps first (Binary (lhs, Pow, rhs)))
  else lhs

and parse_unary_expr ps =
  let sign op =
    let first = advance ps in
    let e = deeper ps max_expr_depth parse_unary_expr in
    mark ps first (Unary (op, e))
  in
  match current_kind ps with
  | MINUS -> sign Neg
  | PLUS -> sign Posv
  | _ -> parse_postfix_expr ps

and parse_postfix_expr ps =
  let first = current ps in
  let base = parse_primary ps in
  let rec loop acc =
    if check ps DOT then (
      ignore (advance ps);
      let e =
        match expect_field ps with
        (* Hardcoded Physics Fields (Map to BodyField) *)
        | "pos" -> BodyField (acc, Pos)
        | "vel" -> BodyField (acc, Vel)
        | "mass" -> BodyField (acc, Mass)
        | "radius" -> BodyField (acc, Radius)
        | "width" -> BodyField (acc, Width)
        | "height" -> BodyField (acc, Height)
        | "accel" -> BodyField (acc, Acceleration)
        | "force" -> BodyField (acc, Force)
        (* Hardcoded Vector Components (Map to Component) *)
        | "x" -> Component (acc, X)
        | "y" -> Component (acc, Y)
        | "hastag" ->
            ignore (expect ps LPAREN);
            let tag_expr = parse_expr ps in
            ignore (expect ps RPAREN);
            HasTag (acc, tag_expr)
        (* Anything else is a Generic Property Access *)
        | f -> PropAccess (acc, f)
      in
      loop (mark ps first e))
    else acc
  in
  loop base

and parse_primary ps =
  let first = current ps in
  match first.kind with
  | FLOAT v ->
      ignore (advance ps);
      mark ps first (Float v)
  | BOOL b ->
      ignore (advance ps);
      mark ps first (Bool b)
  | STRING s ->
      ignore (advance ps);
      mark ps first (Str s)
  | IDENT f when (peek_at ps 1).kind = LPAREN ->
      let functions = [ "mag"; "polar_to_rec"; "rec_to_polar" ] in
      let help =
        match Suggest.hint f functions with
        | "" -> " There are only " ^ String.concat ", " functions ^ "."
        | hint -> hint
      in
      fail (Printf.sprintf "There is no function '%s'.%s" f help)
  | IDENT _ | TIME | STEPS | DT ->
      ignore (advance ps);
      mark ps first (Ident first.text)
  | MAGNITUDE ->
      ignore (advance ps);
      ignore (expect ps LPAREN);
      let e = parse_expr ps in
      ignore (expect ps RPAREN);
      mark ps first (Magnitude e)
  | POLAR_TO_REC ->
      let e = parse_argument ps in
      mark ps first (PolarToRec e)
  | REC_TO_POLAR ->
      let e = parse_argument ps in
      mark ps first (RecToPolar e)
  | LPAREN ->
      (* "(b) {" starts a lambda; but in "if (b) {" the '{' opens the block *)
      if
        (match (peek_at ps 1).kind with IDENT _ -> true | _ -> false)
        && (peek_at ps 2).kind = RPAREN
        && (peek_at ps 3).kind = LBRACE
        && not ps.in_condition
      then (
        ignore (advance ps);
        let p = expect_ident ps in
        ignore (expect ps RPAREN);
        ignore (expect ps LBRACE);
        let b = parse_expr ps in
        ignore (expect ps RBRACE);
        mark ps first (Lambda (p, "time", b)))
      else parse_brackets ps
  | _ -> fail (Printf.sprintf "Expected a value but found %s." (found first))

(* "(e)" is e itself, "(x, y)" is a vector *)
and parse_brackets ps =
  let first = expect ps LPAREN in
  let e1 = parse_expr ps in
  if check ps COMMA then (
    ignore (advance ps);
    let e2 = parse_expr ps in
    ignore (expect ps RPAREN);
    mark ps first (Tuple (e1, e2)))
  else (
    ignore (expect ps RPAREN);
    e1)

(* The argument of polar_to_rec and rec_to_polar: a vector or two numbers *)
and parse_argument ps =
  ignore (advance ps);
  parse_brackets ps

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

let parse_name_list ps =
  ignore (expect ps LPAREN);
  let rec loop acc =
    match current_kind ps with
    | RPAREN -> List.rev acc
    | _ ->
        let name = expect_ident ps in
        if check ps COMMA then (
          ignore (advance ps);
          loop (name :: acc))
        else List.rev (name :: acc)
  in
  let res = loop [] in
  ignore (expect ps RPAREN);
  res

(* --------------------------------------------------
   Statements
   -------------------------------------------------- *)

let statement_words = [ "if"; "print"; "foreach"; "oncollision"; "impulse" ]

let rec parse_stmt ps =
  match current_kind ps with
  | IF ->
      ignore (advance ps);
      ps.in_condition <- true;
      let c = parse_expr ps in
      ps.in_condition <- false;
      let t = parse_braces ps in
      let e =
        if check ps ELSE then (
          ignore (advance ps);
          if check ps IF then
            fail "There is no 'else if'. Write 'else { if ... { ... } }'.";
          Some (parse_braces ps))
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
      ForEach (v, tag, parse_braces ps)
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
      OnCollision (v1, v2, parse_braces ps)
  | IDENT n ->
      let first = advance ps in
      if check ps DOT then begin
        let body = mark ps first (Ident n) in
        ignore (advance ps);
        let prop = expect_field ps in
        ignore (expect ps ASSIGN);
        PropAssign (body, prop, parse_expr ps)
      end
      else if check ps ASSIGN then begin
        ignore (advance ps);
        Assign (n, parse_expr ps)
      end
      else begin
        (* the word itself is wrong, so go back to it *)
        ps.pos <- ps.pos - 1;
        fail
          (Printf.sprintf "'%s' is not a statement, and no '=' follows it.%s" n
             (Suggest.hint n statement_words))
      end
  | _ ->
      fail
        (Printf.sprintf
           "Expected a statement (%s or an assignment) but found %s."
           (String.concat ", " statement_words)
           (found (current ps)))

and parse_block ps =
  let rec loop acc =
    match current_kind ps with
    | RBRACE | EOF -> List.rev acc
    | _ -> loop (parse_stmt ps :: acc)
  in
  loop []

and parse_braces ps =
  ignore (expect ps LBRACE);
  let b = deeper ps max_block_depth parse_block in
  ignore (expect ps RBRACE);
  b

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
  | _ ->
      let t = current ps in
      fail
        (Printf.sprintf
           "Expected circle(radius) or box(width, height) but found %s.%s"
           (found t)
           (Suggest.hint t.text [ "circle"; "box" ]))

let parse_body ps =
  ignore (expect ps BODY);
  let name_pos = ps.pos in
  let n = expect_ident ps in
  ignore (expect ps LBRACE);
  let m, p, v, s = (ref None, ref None, ref None, ref None) in
  let rt, tg, pr = (ref None, ref None, ref []) in
  (* Read "field = value". If a field is given twice, the last value counts. *)
  let warn_twice t =
    let msg =
      Printf.sprintf "'%s' is given twice. Only the last value counts." t.text
    in
    ps.warnings <- (t.place, msg) :: ps.warnings
  in
  let read field parse_value =
    let t = advance ps in
    if Option.is_some !field then warn_twice t;
    ignore (expect ps ASSIGN);
    field := Some (parse_value ps)
  in
  let rec collect () =
    match current_kind ps with
    | RBRACE | EOF -> ()
    | kind ->
        (match kind with
        | MASS -> read m parse_expr
        | POS -> read p parse_expr
        | VEL -> read v parse_expr
        | SHAPE -> read s parse_shape
        | RESTITUTION -> read rt parse_expr
        | TAGS -> read tg parse_expr_list
        | IDENT x ->
            let t = advance ps in
            if List.mem_assoc x !pr then warn_twice t;
            ignore (expect ps ASSIGN);
            let value = parse_expr ps in
            pr := (x, value) :: List.remove_assoc x !pr
        | _ ->
            fail
              (Printf.sprintf
                 "Expected '}' or a field of body '%s' (mass, pos, vel, shape, \
                  restitution, tags or an own property) but found %s."
                 n
                 (found (current ps))));
        collect ()
  in
  collect ();
  ignore (expect ps RBRACE);

  (* 1. Safely extract Position and Shape *)
  let missing field reason =
    (* a misspelled field was read as an own property, so look for it there *)
    let typo =
      match Suggest.nearest field (List.map fst !pr) with
      | Some x -> Printf.sprintf " Did you mean '%s' instead of '%s'?" field x
      | None -> ""
    in
    ps.pos <- name_pos;
    fail (Printf.sprintf "Body '%s' has no '%s'%s.%s" n field reason typo)
  in
  let p_val = match !p with Some x -> x | None -> missing "pos" "" in
  let s_val = match !s with Some x -> x | None -> missing "shape" "" in

  (* 2. Physics Validation: mass and velocity belong together *)
  if Option.is_some !v && Option.is_none !m then
    missing "mass"
      ", but it has 'vel'. A moving body needs both, a fixed body neither";
  if Option.is_some !m && Option.is_none !v then
    missing "vel"
      ", but it has 'mass'. A moving body needs both, a fixed body neither";

  {
    name = n;
    (* 3. A body is Dynamic ONLY if mass and vel were provided *)
    body_type = (if Option.is_some !m then Dynamic else Static);
    mass = !m;
    pos = p_val;
    vel = !v;
    shape = s_val;
    restitution = Option.value !rt ~default:(Float 1.0);
    tags = Option.value !tg ~default:[];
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
      Some (parse_name_list ps))
    else None
  in
  let tt =
    if check ps TARGET_TAGS then (
      ignore (advance ps);
      ignore (expect ps ASSIGN);
      Some (parse_expr_list ps))
    else None
  in
  (match current ps with
  | { kind = IDENT word; _ } ->
      fail
        (Printf.sprintf
           "Expected '}', 'targets' or 'target_tags' but found '%s'.%s" word
           (Suggest.hint word [ "targets"; "target_tags" ]))
  | _ -> ignore (expect ps RBRACE));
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
  let read v =
    let first = advance ps in
    mark ps first (Float v)
  in
  match ((peek_at ps 0).kind, (peek_at ps 1).kind) with
  | FLOAT w, FLOAT h ->
      let width = read w in
      let height = read h in
      { width; height }
  | FLOAT _, _ -> fail "The window needs two numbers: its width and its height."
  | _ -> { width = Float 800.0; height = Float 600.0 }

let is_assignment ps =
  match current_kind ps with
  | IDENT _ -> (peek_at ps 1).kind = ASSIGN
  | _ -> false

(* The parts of a program have a fixed order: window, variables, bodies, forces,
   run. Say what is wrong if something else stands where 'run' is expected. *)
let expect_run ps =
  let t = current ps in
  match t.kind with
  | RUN -> ()
  | EOF -> fail "The program has no 'run' block."
  | BODY -> fail "All bodies must be written before the first force."
  | _ when is_assignment ps ->
      fail "Variables must be written before the first body, or after 'run'."
  | _ ->
      fail
        (Printf.sprintf "Expected 'body', 'force' or 'run' but found %s.%s"
           (found t)
           (Suggest.hint t.text [ "body"; "force"; "run" ]))

let parse_program ps =
  let window = parse_window ps in

  (* Improved global parser: only triggers if it sees IDENT followed by '=' *)
  let rec parse_globals acc =
    if is_assignment ps then parse_globals (parse_stmt ps :: acc)
    else List.rev acc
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
  expect_run ps;
  let run = parse_run ps in
  if not (check ps EOF) then fail "This '}' closes nothing.";
  { window; globals; bodies; forces; run }

let parse source = source |> explode |> tokenize |> make_parser |> parse_program

(* Where everything is written. The strings in the tree are the very strings of
   the tokens, so each name can be found again by its address. *)
let places ps =
  let names = List.map (fun t -> (t.text, t.place)) (Array.to_list ps.tokens) in
  { Place.names; exprs = ps.exprs }
