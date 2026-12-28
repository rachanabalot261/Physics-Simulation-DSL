(* The command line of the compiler: reads the options, then
   file -> Compile.compile -> generated/output.py -> python3 *)

open My_dsl

let usage = "Usage: physim [options] FILE.phys\n\nOptions:"

let write_file path text =
  let folder = Filename.dirname path in
  if not (Sys.file_exists folder) then Sys.mkdir folder 0o755;
  Out_channel.with_open_bin path (fun oc -> output_string oc text)

let count what n = Printf.sprintf "%d %s%s" n what (if n = 1 then "" else "s")

let () =
  let file = ref None in
  let output = ref (Filename.concat "generated" "output.py") in
  let check_only = ref false in
  let no_run = ref false in
  let print = ref false in
  let options = ref Codegen.default_options in
  let set_integrator name =
    options := { !options with verlet = name = "verlet" }
  in
  let spec =
    Arg.align
      [
        ("--check", Arg.Set check_only, " Only look for mistakes");
        ( "--no-run",
          Arg.Set no_run,
          " Write the Python program, but don't start it" );
        ( "-o",
          Arg.Set_string output,
          "FILE Where to write the Python program (generated/output.py)" );
        ( "--print",
          Arg.Set print,
          " Show the program as the parser has understood it" );
        ( "--trails",
          Arg.Unit (fun () -> options := { !options with trails = true }),
          " Draw the way of each moving body" );
        ( "--integrator",
          Arg.Symbol ([ "euler"; "verlet" ], set_integrator),
          " How to compute each step (semi-implicit Euler)" );
      ]
  in
  Arg.parse spec (fun name -> file := Some name) usage;
  let file =
    match !file with
    | Some file -> file
    | None ->
        Arg.usage spec usage;
        exit 2
  in
  try
    let source = My_utils.read_file file in
    let result = Compile.compile ~options:!options ~file source in
    (* "%!": show the messages now, not when the simulation is over *)
    Printf.eprintf "%s%!" (Compile.show_all ~file ~source result.messages);
    if !print then
      Option.iter
        (fun prog -> print_string (Printer.string_of_program prog))
        result.program;
    match result.python with
    | None ->
        let is_error (m : Compile.message) = m.severity = Checker.Error in
        let errors = List.length (List.filter is_error result.messages) in
        Printf.eprintf "%s: no Python program was written.\n"
          (count "error" errors);
        exit 1
    | Some python ->
        if not (!check_only || !print) then begin
          write_file !output python;
          Printf.printf "Python program written to %s\n%!" !output;
          if not !no_run then
            exit (Sys.command ("python3 " ^ Filename.quote !output))
        end
  with Sys_error reason ->
    prerr_endline reason;
    exit 1
