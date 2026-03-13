open My_dsl
open My_utils
open Tokenizer

let source_game = read_file "./simulations/bouncing_balls.phys"

let () =
  let tokens = tokenize (explode source_game) in
  let tokens_as_str = print_tokens tokens in
  print_endline tokens_as_str
