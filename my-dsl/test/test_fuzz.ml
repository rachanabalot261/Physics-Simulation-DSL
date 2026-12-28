(* Random input for the compiler. For every input, it must either write a Python
   program or show an error with a place: no exception, no endless loop.

   FUZZ=100000 dune runtest --force    runs more cases (default: 2000 of each)
   SEED=7 ...                          uses other random numbers *)

open OUnit2
open My_dsl
open Random_program

let from_environment name default =
  match Sys.getenv_opt name with Some n -> int_of_string n | None -> default

let cases = from_environment "FUZZ" 2000
let seed = from_environment "SEED" 1

let repeat f _ctx =
  Random.init seed;
  for _ = 1 to cases do
    f ()
  done

(* what every result of the compiler must look like *)
let check source =
  match Compile.compile ~file:"fuzz.phys" source with
  | exception e ->
      assert_failure
        (Printf.sprintf "%s for this program:\n%s" (Printexc.to_string e) source)
  | { python; messages; _ } ->
      let errors =
        List.filter
          (fun (m : Compile.message) -> m.severity = Checker.Error)
          messages
      in
      let has_place (m : Compile.message) = m.place <> None in
      let as_expected =
        if python = None then errors <> [] && List.for_all has_place errors
        else errors = []
      in
      if not as_expected then
        assert_failure ("no error, or an error without a place:\n" ^ source);
      ignore (Compile.show_all ~file:"fuzz.phys" ~source messages);
      python <> None

let vocabulary =
  List.map fst Tokenizer.keywords
  @ [ "="; "=="; "!="; "<"; ">="; "+"; "-"; "*"; "/"; "^"; "."; "("; ")" ]
  @ [ "{"; "}"; ","; "ball"; "b"; "x"; "k"; "1.0"; "2"; "0"; "1e9"; "\"s\"" ]

let examples =
  Sys.readdir "../examples" |> Array.to_list
  |> List.map (fun name -> My_utils.read_file ("../examples/" ^ name))

let split_words source =
  String.split_on_char '\n' source |> List.concat_map (String.split_on_char ' ')

let random_characters () =
  let char _ =
    if chance 5 then Char.chr (Random.int 256)
    else
      pick
        [
          'a';
          'x';
          '1';
          '0';
          '.';
          'e';
          '"';
          '\\';
          '(';
          ')';
          '{';
          '}';
          '=';
          '-';
          '#';
          ' ';
          '\n';
          '\t';
          ',';
          '_';
          ';';
        ]
  in
  ignore (check (String.init (Random.int 60) char))

let random_words () =
  let words = List.init (Random.int 40) (fun _ -> pick vocabulary) in
  ignore (check (String.concat " " words))

(* one or two words of an example removed, doubled, replaced or swapped *)
let changed_example () =
  let words = Array.of_list (split_words (pick examples)) in
  let position () = Random.int (Array.length words) in
  for _ = 1 to 1 + Random.int 2 do
    let i = position () and j = position () in
    match Random.int 4 with
    | 0 -> words.(i) <- ""
    | 1 -> words.(i) <- words.(i) ^ " " ^ words.(j)
    | 2 -> words.(i) <- pick vocabulary
    | _ ->
        let old = words.(i) in
        words.(i) <- words.(j);
        words.(j) <- old
  done;
  (* a line break after each word, so that a comment ends with its word *)
  ignore (check (String.concat "\n" (Array.to_list words)))

let accepted = ref 0

let random_programs () =
  if check (Printer.string_of_program (random_program ())) then incr accepted

let same_after_printing prog =
  let text = Printer.string_of_program prog in
  match Parser.parse text with
  | exception Parser.ParseError msg -> assert_failure (msg ^ "\n" ^ text)
  | again -> if again <> prog then assert_failure ("another tree:\n" ^ text)

let round_trip () = same_after_printing (random_program ())

let round_trip_of_examples _ctx =
  List.iter (fun source -> same_after_printing (Parser.parse source)) examples

let suite =
  "fuzz"
  >::: [
         "random characters" >:: repeat random_characters;
         "random words" >:: repeat random_words;
         "changed examples" >:: repeat changed_example;
         ( "random programs" >:: fun ctx ->
           repeat random_programs ctx;
           (* otherwise this would only test the error messages *)
           assert_bool "too few correct programs" (!accepted > cases / 3) );
         "print and parse again" >:: repeat round_trip;
         "print and parse the examples" >:: round_trip_of_examples;
       ]

let () = run_test_tt_main suite
