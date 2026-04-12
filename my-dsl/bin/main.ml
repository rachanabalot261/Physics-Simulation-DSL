open My_dsl
open My_utils
open Tokenizer
open Parser
open Codegen
open Checker

let () =
  (* 1. Check arguments immediately *)
  if Array.length Sys.argv < 2 then begin
    Printf.printf "Usage: %s <file.phys>\n" Sys.argv.(0);
    exit 1
  end;

  (* 2. Get the filename and read the file *)
  let filename = Sys.argv.(1) in
  let source_game = read_file filename in

  (* 3. Step 1 - Tokenize *)
  let _tokens = tokenize (explode source_game) in
  (* removed print_tokens *)

  (* 4. Step 2 - Parse *)
  match parse source_game with
  | exception ParseError msg -> Printf.printf "ParseError: %s\n" msg
  | prog ->
      (* removed Printer.print_program *)

      (* Step 3 - Check *)
      let errors, warnings = analyse prog in
      print_endline (p_result (errors, warnings));

      (* Step 4 - Codegen only if no errors *)
      if errors = [] then begin
        generate prog;
        ignore (Sys.command "python3 generated/output.py")
      end
      else
        Printf.printf "Codegen skipped due to %d errors.\n" (List.length errors)
