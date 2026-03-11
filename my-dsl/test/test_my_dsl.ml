open OUnit2
open My_dsl.Tokenizer

let toks s = tokenize (List.of_seq (String.to_seq s))
let toks_no_eof s = List.filter (fun t -> t.kind <> EOF) (toks s)
let kinds s = List.map (fun t -> t.kind) (toks_no_eof s)
let first_kind s = (List.hd (toks s)).kind
let test_is_alpha_lower _ = assert (is_alpha 'a' && is_alpha 'z')
let test_is_alpha_upper _ = assert (is_alpha 'A' && is_alpha 'Z')
let test_is_alpha_underscore _ = assert (is_alpha '_')
let test_is_alpha_digit_false _ = assert (not (is_alpha '5'))
let test_is_alpha_symbol_false _ = assert (not (is_alpha '@'))
let test_is_digit_zero _ = assert (is_digit '0')
let test_is_digit_nine _ = assert (is_digit '9')
let test_is_digit_mid _ = assert (is_digit '5')
let test_is_digit_letter_false _ = assert (not (is_digit 'a'))
let test_is_digit_symbol_false _ = assert (not (is_digit '!'))
let test_soc_basic _ = assert (string_of_chars [ 'h'; 'i' ] = "hi")
let test_soc_empty _ = assert (string_of_chars [] = "")
let test_soc_single _ = assert (string_of_chars [ 'x' ] = "x")
let test_soc_digits _ = assert (string_of_chars [ '1'; '2'; '3' ] = "123")

let test_tok_empty_eof _ =
  let ts = toks "" in
  assert (List.length ts = 1);
  assert ((List.hd ts).kind = EOF)

let test_tok_always_eof _ =
  let ts = toks "body mass" in
  assert ((List.nth ts (List.length ts - 1)).kind = EOF)

let test_tok_all_keywords _ =
  let ks =
    kinds
      "make body force run mass pos vel shape steps dt circle box if lambda \
       var time"
  in
  assert (
    ks
    = [
        MAKE;
        BODY;
        FORCE;
        RUN;
        MASS;
        POS;
        VEL;
        SHAPE;
        STEPS;
        DT;
        CIRCLE;
        BOX;
        IF;
        LAMBDA;
        VAR;
        TIME;
      ])

let test_tok_two_char_ops _ =
  assert (kinds ">=" = [ GE ]);
  assert (kinds "<=" = [ LE ]);
  assert (kinds "!=" = [ NE ])

let test_tok_whitespace_ignored _ =
  assert (kinds "  body   mass  " = [ BODY; MASS ])

let test_tok_newline_ignored _ =
  assert (kinds "body\nmass\nvel" = [ BODY; MASS; VEL ])

let test_tok_comment_stripped _ =
  assert (kinds "body # ignore this\nmass" = [ BODY; MASS ])

let test_tok_float_lit_val _ =
  let t = List.hd (toks "3.14") in
  assert (t.lit_val = "3.14")

let test_tok_keyword_lit_val_empty _ =
  let t = List.hd (toks "body") in
  assert (t.lit_val = "")

let test_tok_kw_prefix_is_ident _ =
  assert (first_kind "bodies" = IDENT "bodies");
  assert (first_kind "maker" = IDENT "maker")

let test_tok_illegal_char_skipped _ =
  assert (kinds "body @ mass" = [ BODY; MASS ])

let test_tok_negative_float _ = assert (kinds "-9.8" = [ MINUS; FLOAT 9.8 ])

let test_tok_body_decl _ =
  assert (
    kinds "body b { mass = 1.0 }"
    = [ BODY; IDENT "b"; LBRACE; MASS; EQUALS; FLOAT 1.0; RBRACE ])

let test_tok_pos_tuple _ =
  assert (
    kinds "pos = (0.0, 0.0)"
    = [ POS; EQUALS; LPAREN; FLOAT 0.0; COMMA; FLOAT 0.0; RPAREN ])

let tests =
  "tokenizer tests"
  >::: [
         "is_alpha_lower" >:: test_is_alpha_lower;
         "is_alpha_upper" >:: test_is_alpha_upper;
         "is_alpha_underscore" >:: test_is_alpha_underscore;
         "is_alpha_digit_false" >:: test_is_alpha_digit_false;
         "is_alpha_symbol_false" >:: test_is_alpha_symbol_false;
         "is_digit_zero" >:: test_is_digit_zero;
         "is_digit_nine" >:: test_is_digit_nine;
         "is_digit_mid" >:: test_is_digit_mid;
         "is_digit_letter_false" >:: test_is_digit_letter_false;
         "is_digit_symbol_false" >:: test_is_digit_symbol_false;
         "soc_basic" >:: test_soc_basic;
         "soc_empty" >:: test_soc_empty;
         "soc_single" >:: test_soc_single;
         "soc_digits" >:: test_soc_digits;
         "tok_empty_eof" >:: test_tok_empty_eof;
         "tok_always_eof" >:: test_tok_always_eof;
         "tok_all_keywords" >:: test_tok_all_keywords;
         "tok_two_char_ops" >:: test_tok_two_char_ops;
         "tok_whitespace" >:: test_tok_whitespace_ignored;
         "tok_newline" >:: test_tok_newline_ignored;
         "tok_comment" >:: test_tok_comment_stripped;
         "tok_float_lit" >:: test_tok_float_lit_val;
         "tok_kw_lit_empty" >:: test_tok_keyword_lit_val_empty;
         "tok_kw_prefix_ident" >:: test_tok_kw_prefix_is_ident;
         "tok_illegal_skip" >:: test_tok_illegal_char_skipped;
         "tok_negative_float" >:: test_tok_negative_float;
         "tok_body_decl" >:: test_tok_body_decl;
         "tok_pos_tuple" >:: test_tok_pos_tuple;
       ]

let _ = run_test_tt_main tests
