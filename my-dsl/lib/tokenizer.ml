type token_kind =
  | BODY
  | FORCE
  | RUN
  | PRINT
  | MASS
  | POS
  | VEL
  | SHAPE
  | STEPS
  | DT
  | CIRCLE
  | BOX
  | IF
  | THEN
  | ELSE
  | TARGETS
  | TARGET_TAGS
  | TAGS
  | HASTAG
  | RESTITUTION
  | TIME
  | FOREACH
  | ONCOLLISION
  | IMPULSE
  | MAGNITUDE
  | POLAR_TO_REC
  | REC_TO_POLAR
  | ASSIGN
  | AND
  | OR
  | NOT
  | COMMA
  | LPAREN
  | RPAREN
  | LBRACE
  | RBRACE
  | DOT
  | PLUS
  | MINUS
  | STAR
  | SLASH
  | POW
  | GT
  | LT
  | GE
  | LE
  | NE
  | EQUALS
  | IDENT of string
  | FLOAT of float
  | STRING of string
  | BOOL of bool
  | EOF

type token = {
  kind : token_kind;
  text : string;
  lit_val : string;
  place : Place.t;
}

exception LexerError of Place.t * string

(* Every word with a fixed meaning. The same list serves to read a word, to name
   it in a message, and to find the word that was meant after a typing mistake. *)
let keywords =
  [
    ("true", BOOL true);
    ("false", BOOL false);
    ("and", AND);
    ("or", OR);
    ("not", NOT);
    ("body", BODY);
    ("force", FORCE);
    ("run", RUN);
    ("mass", MASS);
    ("pos", POS);
    ("vel", VEL);
    ("shape", SHAPE);
    ("steps", STEPS);
    ("dt", DT);
    ("circle", CIRCLE);
    ("box", BOX);
    ("if", IF);
    ("then", THEN);
    ("else", ELSE);
    ("time", TIME);
    ("targets", TARGETS);
    ("hastag", HASTAG);
    ("target_tags", TARGET_TAGS);
    ("tags", TAGS);
    ("restitution", RESTITUTION);
    ("print", PRINT);
    ("foreach", FOREACH);
    ("oncollision", ONCOLLISION);
    ("impulse", IMPULSE);
    ("mag", MAGNITUDE);
    ("polar_to_rec", POLAR_TO_REC);
    ("rec_to_polar", REC_TO_POLAR);
  ]

(* helper functions *)

let is_alpha c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
let is_digit c = c >= '0' && c <= '9'
let string_of_chars chars = String.of_seq (List.to_seq chars)

(* What to write instead of a character that PhySim does not know *)
let advice = function
  | ';' -> " Statements need no ';' between them."
  | '\'' -> " Strings are written with double quotes."
  | '[' | ']' -> " A vector is written with round brackets: (x, y)."
  | '&' -> " Write 'and'."
  | '|' -> " Write 'or'."
  | '!' -> " Write 'not', or '!=' for \"not equal\"."
  | '_' -> " A name starts with a letter."
  | _ -> ""

(* lexer *)

(* One rule per kind of token. [line] and [col] are the place of the next
   character. The tokens found so far are kept in [acc], the last one first; so
   the recursion is a loop and needs no stack, however long the program is. *)
let rec scan line col acc chars =
  let token kind text lit_val len rest =
    let place = { Place.line; col; len } in
    scan line (col + len) ({ kind; text; lit_val; place } :: acc) rest
  in
  let symbol kind text rest = token kind text "" (String.length text) rest in
  let error len msg = raise (LexerError ({ Place.line; col; len }, msg)) in
  match chars with
  | [] ->
      (* the end is just behind the last token, not on the empty line after it *)
      let place =
        match acc with
        | { place = { line; col; len }; _ } :: _ ->
            { Place.line; col = col + len; len = 1 }
        | [] -> { Place.line = 1; col = 1; len = 1 }
      in
      List.rev ({ kind = EOF; text = ""; lit_val = ""; place } :: acc)
  (* whitespace *)
  | '\n' :: t -> scan (line + 1) 1 acc t
  | (' ' | '\r' | '\t') :: t -> scan line (col + 1) acc t
  (* comments *)
  | '#' :: t ->
      let rec skip_comment = function
        | ('\n' :: _ | []) as rest -> rest
        | _ :: rest -> skip_comment rest
      in
      scan line col acc (skip_comment t)
  (* two-character operators *)
  | '>' :: '=' :: t -> symbol GE ">=" t
  | '<' :: '=' :: t -> symbol LE "<=" t
  | '!' :: '=' :: t -> symbol NE "!=" t
  | '=' :: '=' :: t -> symbol EQUALS "==" t
  (* symbols *)
  | '{' :: t -> symbol LBRACE "{" t
  | '}' :: t -> symbol RBRACE "}" t
  | '(' :: t -> symbol LPAREN "(" t
  | ')' :: t -> symbol RPAREN ")" t
  | '=' :: t -> symbol ASSIGN "=" t
  | ',' :: t -> symbol COMMA "," t
  (* operators *)
  | '+' :: t -> symbol PLUS "+" t
  | '-' :: t -> symbol MINUS "-" t
  | '*' :: t -> symbol STAR "*" t
  | '/' :: t -> symbol SLASH "/" t
  | '^' :: t -> symbol POW "^" t
  | '>' :: t -> symbol GT ">" t
  | '<' :: t -> symbol LT "<" t
  | '.' :: t -> symbol DOT "." t
  (* numbers *)
  | c :: t when is_digit c -> (
      let rec read_num acc chars =
        match chars with
        | d :: rest when is_digit d || d = '.' -> read_num (d :: acc) rest
        | ('e' | 'E') :: (('+' | '-') as sign) :: d :: rest when is_digit d ->
            read_num (d :: sign :: 'e' :: acc) rest
        | ('e' | 'E') :: d :: rest when is_digit d ->
            read_num (d :: 'e' :: acc) rest
        | rest -> (string_of_chars (List.rev acc), rest)
      in
      let n_str, rest = read_num [ c ] t in
      let len = String.length n_str in
      match float_of_string_opt n_str with
      | Some v when Float.is_finite v -> token (FLOAT v) n_str n_str len rest
      | Some _ -> error len (Printf.sprintf "The number %s is too large." n_str)
      | None ->
          error len
            (Printf.sprintf
               "'%s' is not a valid number. Does it have more than one decimal \
                point?"
               n_str))
  (* strings *)
  | '"' :: t ->
      (* [len] counts the characters in the source, with quotes and backslashes *)
      let rec read_str acc len = function
        | '"' :: rest -> (string_of_chars (List.rev acc), len + 1, rest)
        | '\n' :: _ | [] ->
            error len "This string is not closed with a double quote (\")."
        | '\\' :: 'n' :: rest -> read_str ('\n' :: acc) (len + 2) rest
        | '\\' :: 't' :: rest -> read_str ('\t' :: acc) (len + 2) rest
        | '\\' :: '"' :: rest -> read_str ('"' :: acc) (len + 2) rest
        | '\\' :: '\\' :: rest -> read_str ('\\' :: acc) (len + 2) rest
        | c :: rest -> read_str (c :: acc) (len + 1) rest
      in
      let s, len, rest = read_str [] 1 t in
      token (STRING s) s s len rest
  (* identifiers / keywords *)
  | c :: t when is_alpha c -> (
      let rec read_id acc = function
        | d :: rest when is_alpha d || is_digit d || d = '_' ->
            read_id (d :: acc) rest
        | rest -> (string_of_chars (List.rev acc), rest)
      in
      let id, rest = read_id [ c ] t in
      let len = String.length id in
      match List.assoc_opt id keywords with
      | Some (BOOL b) -> token (BOOL b) id id len rest
      | Some kind -> token kind id "" len rest
      | None -> token (IDENT id) id "" len rest)
  (* error *)
  | c :: t ->
      (* letters such as an umlaut need up to three more bytes (UTF-8) *)
      let rec more n = function
        | ('\x80' .. '\xbf' as d) :: t when n > 0 -> d :: more (n - 1) t
        | _ -> []
      in
      let bytes = c :: more 3 t in
      let shown =
        if c = '\'' then "\"'\""
        else if c > ' ' && (c < '\x7f' || List.length bytes > 1) then
          Printf.sprintf "'%s'" (string_of_chars bytes)
        else Printf.sprintf "with the code %d" (Char.code c)
      in
      error (List.length bytes)
        (Printf.sprintf "Unexpected character %s.%s" shown (advice c))

let tokenize chars = scan 1 1 [] chars

(* How a kind of token is written in a program, for messages *)
let spelling = function
  | ASSIGN -> "="
  | COMMA -> ","
  | LPAREN -> "("
  | RPAREN -> ")"
  | LBRACE -> "{"
  | RBRACE -> "}"
  | kind -> fst (List.find (fun (_, k) -> k = kind) keywords)

(* What the parser found, for messages *)
let found tok =
  match tok.kind with
  | EOF -> "the end of the program"
  | STRING _ -> "a string"
  | _ -> Printf.sprintf "'%s'" tok.text
