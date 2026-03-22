open My_dsl
open My_utils
open Tokenizer
open Parser

let source_game = read_file "./simulations/bouncing_balls.phys"

let () =
  let tokens = tokenize (explode source_game) in
  let tokens_as_str = print_tokens tokens in
  print_endline tokens_as_str

let () =
  match parse source_game with
  | prog              -> Printer.print_program prog
  | exception ParseError msg -> Printf.printf "ParseError: %s\n" msg