(* Writes random programs that test_generated.py runs with Python:

   write_programs.exe FOLDER COUNT SEED

   run_N.phys, run_N.py       whole programs; they must run without a crash
   value_N.phys, value_N.py   200 print statements with random expressions
   value_N.txt                what they must print, computed by Evaluate *)

open My_dsl
open Ast

let write path text =
  Out_channel.with_open_bin path (fun oc -> output_string oc text)

(* Some Python for the program, if the checker accepts it *)
let compile name prog =
  let source = Printer.string_of_program prog in
  match (Compile.compile ~file:(name ^ ".phys") source).python with
  | Some python -> Some (source, python)
  | None -> None

let rec accepted_program name =
  match compile name (Random_program.random_program ()) with
  | Some result -> result
  | None -> accepted_program name

(* Nothing moves in this scene, so all values stay as they are at the start. *)
let scene =
  Parser.parse
    {|
200.0 150.0
a = 2.5
b = -3.0
max = 0.1 + 0.2
v = (3.0, -4.0)
abs = v / 3.0 + (a, b)
yes = a > b
name = "one \"two\" \\ three"
body ball {
  mass = 2.5 pos = (40.0, 50.5) vel = (0.0, 0.0) shape = circle(10.0)
  tags = ("a", "red") energy = 5.0 list = v * 2.0
}
body math { pos = (120.0, 20.0) shape = box(50.0, 12.5) friend = ball }
run { steps = 1.0 dt = 0.016 }
|}

let scope =
  let members (b : body) =
    let env = Checker.declared_types scene in
    let own (p, _) = (p, Hashtbl.find env (Checker.member b.name p)) in
    (b.name, Checker.fields_of b @ List.map own b.properties)
  in
  let globals =
    let env = Checker.declared_types scene in
    List.filter_map
      (function Assign (x, _) -> Some (x, Hashtbl.find env x) | _ -> None)
      scene.globals
  in
  { Random_program.vars = globals; members = List.map members scene.bodies }

let start = Evaluate.start scene

(* a random expression that is correct and has a value, and this value *)
let rec expression_with_value () =
  let e = Random_program.expr scope 4 (Random_program.some_type ()) in
  let prog = { scene with run = { scene.run with body = [ Print [ e ] ] } } in
  if fst (Checker.analyse prog) <> [] then expression_with_value ()
  else
    match Evaluate.eval start e with
    | exception Evaluate.No_value -> expression_with_value ()
    | value -> (e, value)

let () =
  let folder = Sys.argv.(1) in
  let count = int_of_string Sys.argv.(2) in
  Random.init (int_of_string Sys.argv.(3));
  for i = 1 to count do
    let name = Printf.sprintf "run_%d" i in
    let source, python = accepted_program name in
    write (Filename.concat folder (name ^ ".phys")) source;
    write (Filename.concat folder (name ^ ".py")) python
  done;
  for i = 1 to max 1 (count / 20) do
    let name = Printf.sprintf "value_%d" i in
    let pairs = List.init 200 (fun _ -> expression_with_value ()) in
    let body = List.map (fun (e, _) -> Print [ e ]) pairs in
    match compile name { scene with run = { scene.run with body } } with
    | None -> failwith "the checker rejects a program that it has accepted"
    | Some (source, python) ->
        let values = List.map (fun (_, v) -> Evaluate.print v ^ "\n") pairs in
        write (Filename.concat folder (name ^ ".phys")) source;
        write (Filename.concat folder (name ^ ".py")) python;
        write (Filename.concat folder (name ^ ".txt")) (String.concat "" values)
  done
