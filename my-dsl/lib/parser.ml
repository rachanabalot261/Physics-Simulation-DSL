open Tokenizer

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

let rec parse_expr ps = parse_if_expr ps (* entry point *)
and parse_if_expr _ps = failwith "TODO" (* if e then e else e → IfExpr *)
and parse_or_expr _ps = failwith "TODO" (* e or e *)
and parse_and_expr _ps = failwith "TODO" (* e and e *)
and parse_not_expr _ps = failwith "TODO" (* not e *)
and parse_cmp_expr _ps = failwith "TODO" (* == != < <= > >= non-associative *)
and parse_add_expr _ps = failwith "TODO" (* + - *)
and parse_mul_expr _ps = failwith "TODO" (* * / *)
and parse_unary_expr _ps = failwith "TODO" (* unary - + *)
and parse_postfix_expr _ps = failwith "TODO" (* e.pos e.vel e.mass e.x e.y *)

and parse_primary _ps =
  failwith "TODO" (* float | bool | time | ident | (e) | (e,e) *)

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
