open OUnit2
open My_dsl.Tokenizer

(* --- Test Utilities --- *)

let toks s = tokenize (List.of_seq (String.to_seq s))
let toks_no_eof s = List.filter (fun t -> t.kind <> EOF) (toks s)
let kinds s = List.map (fun t -> t.kind) (toks_no_eof s)
let first_kind s = (List.hd (toks s)).kind

(* --- 1. Character Helper Tests --- *)

let test_is_alpha _ =
  assert (is_alpha 'a' && is_alpha 'Z' && is_alpha '_');
  assert (not (is_alpha '5'));
  assert (not (is_alpha '@'))

let test_is_digit _ =
  assert (is_digit '0' && is_digit '9' && is_digit '5');
  assert (not (is_digit 'a'))

let test_soc _ =
  assert (string_of_chars [ 'O'; 'C'; 'a'; 'm'; 'l' ] = "OCaml");
  assert (string_of_chars [] = "")

(* --- 2. Basic Structural Tests --- *)

let test_tok_empty _ = assert (kinds "" = [])
let test_tok_eof _ = assert ((List.hd (List.rev (toks "run"))).kind = EOF)
let test_tok_whitespace _ = assert (kinds "  body \t\n mass  " = [ BODY; MASS ])

let test_tok_comments _ =
  assert (kinds "pos # inline comment\nvel" = [ POS; VEL ])

(* --- 3. Numeric & Literal Tests --- *)

let test_tok_float_basic _ = assert (kinds "3.14" = [ FLOAT 3.14 ])
let test_tok_float_negative _ = assert (kinds "-9.8" = [ MINUS; FLOAT 9.8 ])

let test_tok_sci_pos _ =
  assert (kinds "12000000000.0" = [ FLOAT 12000000000.0 ])

let test_tok_sci_neg _ = assert (kinds "5.5E-2" = [ FLOAT 0.055 ])
let test_tok_string_basic _ = assert (kinds "\"hello\"" = [ STRING "hello" ])
let test_tok_string_escapes _ = assert (kinds "\"a\\nb\"" = [ STRING "a\nb" ])

let test_tok_string_quotes _ =
  assert (kinds "\"\\\"hi\\\"\"" = [ STRING "\"hi\"" ])

(* --- 4. Operator Tests --- *)

let test_tok_math_ops _ =
  assert (kinds "+ - * / ^" = [ PLUS; MINUS; STAR; SLASH; POW ])

let test_tok_pow_op _ = assert (kinds "x ^ 2" = [ IDENT "x"; POW; FLOAT 2.0 ])

let test_tok_comp_ops _ =
  assert (kinds "== != > < >= <=" = [ EQUALS; NE; GT; LT; GE; LE ])

let test_tok_logic_ops _ = assert (kinds "and or not" = [ AND; OR; NOT ])

let test_tok_symbols _ =
  assert (
    kinds "= . , { } ( )"
    = [ ASSIGN; DOT; COMMA; LBRACE; RBRACE; LPAREN; RPAREN ])

(* --- 5. Keyword Tests (Core & Physics) --- *)

let test_tok_kw_simulation _ =
  assert (kinds "run steps dt time" = [ RUN; STEPS; DT; TIME ])

let test_tok_kw_body _ =
  assert (kinds "body mass pos vel shape" = [ BODY; MASS; POS; VEL; SHAPE ])

let test_tok_kw_shapes _ = assert (kinds "circle box" = [ CIRCLE; BOX ])

let test_tok_kw_physics _ =
  assert (kinds "restitution force" = [ RESTITUTION; FORCE ])

let test_tok_kw_tags _ =
  assert (kinds "tags targets target_tags" = [ TAGS; TARGETS; TARGET_TAGS ])

(* --- 6. Keyword Tests (Events & Math Functions) --- *)

let test_tok_kw_events _ =
  assert (kinds "on_collision for_body" = [ ONCOLLISION; FOREACH ])

let test_tok_kw_magnitude _ = assert (kinds "magnitude" = [ MAGNITUDE ])
let test_tok_kw_impulse _ = assert (kinds "impulse" = [ IMPULSE ])

let test_tok_kw_conversion _ =
  assert (kinds "polar_to_rec rec_to_polar" = [ POLAR_TO_REC; REC_TO_POLAR ])

let test_tok_kw_control _ = assert (kinds "if then else" = [ IF; THEN; ELSE ])
let test_tok_kw_io _ = assert (kinds "print" = [ PRINT ])

(* --- 7. Identifier & Edge Case Tests --- *)

let test_tok_ident _ = assert (kinds "my_var_123" = [ IDENT "my_var_123" ])
let test_tok_ident_prefix _ = assert (first_kind "bodies" = IDENT "bodies")
let test_tok_lit_val_float _ = assert ((List.hd (toks "42.0")).lit_val = "42.0")
let test_tok_lit_val_kw _ = assert ((List.hd (toks "body")).lit_val = "")

(* --- 8. Complex Snippet Tests --- *)

let test_complex_math _ =
  assert (
    kinds "magnitude(v) ^ 2.0"
    = [ MAGNITUDE; LPAREN; IDENT "v"; RPAREN; POW; FLOAT 2.0 ])

let test_body_decl _ =
  let code = "body b1 { mass = 1.5, tags = \"player\" }" in
  assert (
    kinds code
    = [
        BODY;
        IDENT "b1";
        LBRACE;
        MASS;
        ASSIGN;
        FLOAT 1.5;
        COMMA;
        TAGS;
        ASSIGN;
        STRING "player";
        RBRACE;
      ])

let test_collision_logic _ =
  let code = "on_collision { impulse = magnitude(vel) * 0.5 }" in
  assert (
    kinds code
    = [
        ONCOLLISION;
        LBRACE;
        IMPULSE;
        ASSIGN;
        MAGNITUDE;
        LPAREN;
        VEL;
        RPAREN;
        STAR;
        FLOAT 0.5;
        RBRACE;
      ])

(* --- Main Test Suite --- *)

let tests =
  "expanded tokenizer tests"
  >::: [
         "is_alpha" >:: test_is_alpha;
         "is_digit" >:: test_is_digit;
         "soc" >:: test_soc;
         "eof" >:: test_tok_eof;
         "empty" >:: test_tok_empty;
         "whitespace" >:: test_tok_whitespace;
         "comments" >:: test_tok_comments;
         "float_basic" >:: test_tok_float_basic;
         "float_neg" >:: test_tok_float_negative;
         "sci_pos" >:: test_tok_sci_pos;
         "sci_neg" >:: test_tok_sci_neg;
         "string_basic" >:: test_tok_string_basic;
         "string_escapes" >:: test_tok_string_escapes;
         "string_quotes" >:: test_tok_string_quotes;
         "math_ops" >:: test_tok_math_ops;
         "pow_op" >:: test_tok_pow_op;
         "comp_ops" >:: test_tok_comp_ops;
         "logic_ops" >:: test_tok_logic_ops;
         "symbols" >:: test_tok_symbols;
         "kw_simulation" >:: test_tok_kw_simulation;
         "kw_body" >:: test_tok_kw_body;
         "kw_shapes" >:: test_tok_kw_shapes;
         "kw_physics" >:: test_tok_kw_physics;
         "kw_tags" >:: test_tok_kw_tags;
         "kw_events" >:: test_tok_kw_events;
         "kw_magnitude" >:: test_tok_kw_magnitude;
         "kw_impulse" >:: test_tok_kw_impulse;
         "kw_conversion" >:: test_tok_kw_conversion;
         "kw_control" >:: test_tok_kw_control;
         "kw_io" >:: test_tok_kw_io;
         "ident" >:: test_tok_ident;
         "ident_prefix" >:: test_tok_ident_prefix;
         "lit_val_float" >:: test_tok_lit_val_float;
         "lit_val_kw" >:: test_tok_lit_val_kw;
         "complex_math" >:: test_complex_math;
         "body_decl" >:: test_body_decl;
         "collision_logic" >:: test_collision_logic;
       ]

let _ = run_test_tt_main tests
