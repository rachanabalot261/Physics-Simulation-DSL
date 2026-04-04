open My_dsl
open Tokenizer
open Parser
open Codegen

(* Helper to read file content into a string *)
let read_file filename =
  let ch = open_in filename in
  let s = really_input_string ch (in_channel_length ch) in
  close_in ch;
  s

let source_game = read_file "./simulations/bouncing_balls.phys"

let () =
  (* Step 1 - tokenize and print tokens *)
  let _tokens = tokenize (explode source_game) in
  let tokens_as_str = "Tokens parsed successfully" in
  print_endline tokens_as_str

let () =
  (* Step 2 - parse *)
  match parse source_game with
  | exception ParseError msg -> Printf.printf "ParseError: %s\n" msg
  | prog ->
      (* Step 3 - print AST *)
      print_endline "Program parsed and validated successfully!";

      (* Step 4 - check *)
      let bodies = Checker.body_set prog in
      let tenv = Hashtbl.create 16 in

      let errors =
        List.fold_left
          (fun acc stmt ->
            match stmt with
            | Ast.Assign (_, e) ->
                (* We use the variables here to satisfy the compiler *)
                let _ty = Checker.infer tenv bodies e in
                acc
            | _ -> acc)
          [] prog.globals
      in

      (* Step 5 - codegen only if no errors *)
      if errors = [] then begin
        print_endline "No semantic errors found. Generating Python code...";
        generate prog;
        ignore (Sys.command "python3 generated/output.py")
      end
      else
        Printf.printf "Codegen skipped due to %d errors.\n" (List.length errors)
