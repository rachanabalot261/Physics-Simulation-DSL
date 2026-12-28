(* The whole compiler: from the text of a program to Python, or to messages that
   show where the mistakes are. *)

type message = {
  place : Place.t option;
  severity : Checker.severity;
  text : string;
}

type result = {
  python : string option; (* only if there are no errors *)
  program : Ast.program option;
  messages : message list; (* from the top of the file to the bottom *)
}

(* A whole expression or a name can be looked up. If the generator or a test has
   made it, it has no place. *)
let place_of table = function
  | Checker.Name x -> Place.of_name table x
  | Checker.Expr e -> Place.of_expr table e
  | Checker.Program -> None

let sort_messages messages =
  let key m =
    match m.place with
    | Some { line; col; _ } -> (line, col)
    | None -> (max_int, 0)
  in
  List.stable_sort (fun a b -> compare (key a) (key b)) messages

(* Places are searched in lists, which would take minutes for longer programs. *)
let max_tokens = 50_000

let compile ?options ~file source =
  let error place text =
    let message = { place = Some place; severity = Checker.Error; text } in
    { python = None; program = None; messages = [ message ] }
  in
  if not (String.is_valid_utf_8 source) then
    let start = { Place.line = 1; col = 1; len = 1 } in
    error start "This file is not a text in UTF-8."
  else
    match Tokenizer.tokenize (My_utils.explode source) with
    | exception Tokenizer.LexerError (place, text) -> error place text
    | tokens when List.length tokens > max_tokens ->
        error (List.nth tokens max_tokens).place
          (Printf.sprintf
             "This program is too long: it has more than %d words and symbols."
             max_tokens)
    | tokens -> (
        let state = Parser.make_parser tokens in
        match Parser.parse_program state with
        | exception Parser.ParseError text ->
            error (Parser.current state).place text
        | prog ->
            let table = Parser.places state in
            let of_diagnostic { Checker.severity; msg; about } =
              { place = place_of table about; severity; text = msg }
            in
            let of_warning (place, text) =
              { place = Some place; severity = Checker.Warning; text }
            in
            let errors, warnings = Checker.analyse prog in
            let messages =
              List.map of_diagnostic (errors @ warnings)
              @ List.map of_warning state.warnings
            in
            let line_of e =
              Option.map (fun (p : Place.t) -> p.line) (Place.of_expr table e)
            in
            let python =
              if errors = [] then
                Some (Codegen.generate ?options ~line_of ~source:file prog)
              else None
            in
            { python; program = Some prog; messages = sort_messages messages })

(* -------------------------------------------------- *)
(* Showing messages                                   *)
(* -------------------------------------------------- *)

(* For example:
     ball.phys:3:9: error: 'x' is used before it was declared.
      3 |   pos = (x, 2.0)
        |          ^ *)
let show ~file ~lines message =
  let kind =
    match message.severity with Error -> "error" | Warning -> "warning"
  in
  match message.place with
  | None -> Printf.sprintf "%s: %s: %s\n" file kind message.text
  | Some { line; col; len } ->
      let source_line = lines.(line - 1) in
      (* Put [mark] below each character from the byte [first] on. A character
         such as an umlaut has several bytes, but needs only one mark. A tab
         stays a tab, so that all marks stand in the right place. *)
      let below first count mark =
        let last = min (first + count) (String.length source_line) in
        String.sub source_line first (max 0 (last - first))
        |> My_utils.explode
        |> List.filter_map (function
          | '\x80' .. '\xbf' -> None (* not the first byte of a character *)
          | '\t' when mark = ' ' -> Some '\t'
          | _ -> Some mark)
        |> Tokenizer.string_of_chars
      in
      let number = string_of_int line in
      let margin = String.make (String.length number) ' ' in
      let carets =
        match below (col - 1) len '^' with "" -> "^" | carets -> carets
      in
      Printf.sprintf "%s:%d:%d: %s: %s\n %s | %s\n %s | %s%s\n" file line col
        kind message.text number source_line margin
        (below 0 (col - 1) ' ')
        carets

let show_all ~file ~source messages =
  let lines = Array.of_list (String.split_on_char '\n' source) in
  String.concat "" (List.map (show ~file ~lines) messages)
