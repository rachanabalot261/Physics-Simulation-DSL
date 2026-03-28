open My_dsl
open My_utils
open Tokenizer
open Parser
open Codegen
open Checker

let source_game = read_file "./simulations/bouncing_balls.phys"

let () =
  (* Step 1 - tokenize and print tokens *)
  let tokens = tokenize (explode source_game) in
  let tokens_as_str = print_tokens tokens in
  print_endline tokens_as_str

let () =
  (* Step 2 - parse *)
  match parse source_game with
  | exception ParseError msg ->
      Printf.printf "ParseError: %s\n" msg
  | prog ->
      (* Step 3 - print AST *)
      Printer.print_program prog;
      (* Step 4 - check *)
      let (errors, warnings) = analyse prog in
      print_endline (p_result (errors, warnings));
      (* Step 5 - codegen only if no errors *)
      if errors = [] then begin
        generate prog;
        ignore (Sys.command "python3 generated/output.py")
      end else
        Printf.printf "Codegen skipped due to errors.\n"