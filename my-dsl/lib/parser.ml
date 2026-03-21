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
   Expressions
   Precedence: if → or → and → not → cmp → add → mul → unary → postfix → primary
   -------------------------------------------------- *)

let rec parse_expr ps = parse_add_expr ps (* entry point *)
and parse_if_expr _ps = failwith "TODO" (* if e then e else e → IfExpr *)
and parse_or_expr _ps = failwith "TODO" (* e or e *)
and parse_and_expr _ps = failwith "TODO" (* e and e *)
and parse_not_expr _ps = failwith "TODO" (* not e *)
and parse_cmp_expr _ps = failwith "TODO" (* == != < <= > >= non-associative *)

and parse_add_expr ps =
  let lhs = parse_mul_expr ps in
  let rec loop acc =
    match current_kind ps with
    | PLUS  -> ignore (advance ps); loop (Binary (acc, Add, parse_mul_expr ps))
    | MINUS -> ignore (advance ps); loop (Binary (acc, Sub, parse_mul_expr ps))
    | _     -> acc
  in loop lhs (* + - *)

and parse_mul_expr ps =
  let lhs = parse_unary_expr ps in
  let rec loop acc =
    match current_kind ps with
    | STAR  -> ignore (advance ps); loop (Binary (acc, Mul, parse_unary_expr ps))
    | SLASH -> ignore (advance ps); loop (Binary (acc, Div, parse_unary_expr ps))
    | _     -> acc
  in loop lhs (* * / *)

and parse_unary_expr ps =
  match current_kind ps with
  | MINUS -> ignore (advance ps); Unary (Neg,  parse_unary_expr ps)
  | PLUS  -> ignore (advance ps); Unary (Posv, parse_unary_expr ps)
  | _     -> parse_postfix_expr ps (* unary - + *)
  
and parse_postfix_expr ps =
  let base = parse_primary ps in
  let rec loop acc =
    if check ps DOT then begin
      ignore (advance ps);              (* consume . *)
      let field = (advance ps).text in  (* consume field name *)
      match field with
      | "pos"  -> loop (BodyField (acc, Pos))
      | "vel"  -> loop (BodyField (acc, Vel))
      | "mass" -> loop (BodyField (acc, Mass))
      | "x"    -> loop (Component (acc, X))
      | "y"    -> loop (Component (acc, Y))
      | other  -> raise (ParseError (Printf.sprintf "Unknown field .%s" other))
    end else acc
  in
  loop base (* e.pos e.vel e.mass e.x e.y *)

and parse_primary ps =
  match current_kind ps with

  | FLOAT v ->
      ignore (advance ps);
      Float v

  | TIME ->
      ignore (advance ps);
      Ident "time"

  | IDENT name ->
      ignore (advance ps);
      Ident name

  (* lookahead to distinguish:
       ( IDENT ) { → Lambda
       ( e, e )    → Tuple
       ( e )       → grouping *)
  | LPAREN ->
      if (match (peek_at ps 1).kind with IDENT _ -> true | _ -> false)
         && (peek_at ps 2).kind = RPAREN
         && (peek_at ps 3).kind = LBRACE
      then begin
        ignore (advance ps);             (* consume ( *)
        let param = expect_ident ps in   (* body name e.g. "b" *)
        ignore (expect ps RPAREN);       (* consume ) *)
        ignore (expect ps LBRACE);       (* consume { *)
        let body = parse_expr ps in      (* lambda body expression *)
        ignore (expect ps RBRACE);       (* consume } *)
        Lambda (param, "time", body)     (* time always implicitly available *)
      end else begin
        ignore (advance ps);             (* consume ( *)
        let e1 = parse_expr ps in
        if check ps COMMA then begin
          ignore (advance ps);           (* consume , *)
          let e2 = parse_expr ps in
          ignore (expect ps RPAREN);     (* consume ) *)
          Tuple (e1, e2)
        end else begin
          ignore (expect ps RPAREN);     (* consume ) *)
          e1                             (* just grouping *)
        end
      end

  | k -> raise (ParseError (Printf.sprintf "Unexpected token %s" (kind_to_string k)))


(* --------------------------------------------------
   Statements
   -------------------------------------------------- *)

(* IDENT = expr  |  if expr { block } — if here is a guard, produces no value *)
let parse_stmt _ps = failwith "TODO"
and parse_block _ps = failwith "TODO" (* stmt* until } or EOF *)

(* --------------------------------------------------
   Declarations
   -------------------------------------------------- *)

let parse_shape _ps = failwith "TODO" (* circle(e) | box(e,e) *)
let parse_body _ps = failwith "TODO" (* body NAME { pos shape [mass] [vel] } *)
let parse_force _ps = failwith "TODO" (* force { (param) { expr } [targets] } *)
let parse_run _ps = failwith "TODO" (* run { steps dt stmt* } *)

let parse_window _ps =
  failwith "TODO" (* window { width height } — optional, defaults 800x600 *)

(* --------------------------------------------------
   Entry point
   -------------------------------------------------- *)

(* [window]  body*  force*  (IDENT = expr)*  run  EOF *)
let parse_program _ps = failwith "TODO"

let parse source =
  source |> String.to_seq |> List.of_seq |> tokenize |> make_parser
  |> parse_program
