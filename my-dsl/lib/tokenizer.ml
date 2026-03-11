
type token_kind =
  | MAKE | BODY | FORCE | RUN | MASS | POS | VEL | SHAPE | STEPS | DT
  | CIRCLE | BOX
  | IF | LAMBDA | VAR | TIME
  | EQUALS | COMMA | LPAREN | RPAREN | LBRACE | RBRACE
  | PLUS | MINUS | STAR | SLASH
  | GT | LT | GE | LE | NE
  | IDENT of string
  | FLOAT of float
  | EOF

type token = { kind : token_kind; text : string; lit_val : string; }

(* helper functions *)

let is_alpha c =
  (c >= 'a' && c <= 'z') ||
  (c >= 'A' && c <= 'Z') ||
  c = '_'

let is_digit c =
  (c >= '0' && c <= '9')

let string_of_chars chars =
  String.concat "" (List.map (String.make 1) chars)

(* lexer *)

let rec tokenize chars =
  match chars with

  | [] -> [{ kind = EOF; text = ""; lit_val= "" }]

  (* whitespace *)
  | (' ' | '\n' | '\r' | '\t') :: t ->
      tokenize t

  (* comments *)
  | '#' :: t ->
      let rec skip_comment = function
        | '\n' :: rest -> tokenize rest
        | [] -> [{ kind = EOF; text = ""; lit_val= "" }]
        | _ :: rest -> skip_comment rest
      in
      skip_comment t

  (* two-character operators *)
  | '>' :: '=' :: t ->
      { kind = GE; text = ">="; lit_val = "" } :: tokenize t

  | '<' :: '=' :: t ->
      { kind = LE; text = "<="; lit_val = "" } :: tokenize t

  | '!' :: '=' :: t ->
      { kind = NE; text = "!="; lit_val = "" } :: tokenize t

  (* symbols *)
  | '{' :: t -> { kind = LBRACE; text = "{"; lit_val = "" } :: tokenize t
  | '}' :: t -> { kind = RBRACE; text = "}"; lit_val = "" } :: tokenize t
  | '(' :: t -> { kind = LPAREN; text = "("; lit_val = "" } :: tokenize t
  | ')' :: t -> { kind = RPAREN; text = ")"; lit_val = "" } :: tokenize t
  | '=' :: t -> { kind = EQUALS; text = "="; lit_val = "" } :: tokenize t
  | ',' :: t -> { kind = COMMA; text = ","; lit_val = "" } :: tokenize t

  (* operators *)
  | '+' :: t -> { kind = PLUS; text = "+"; lit_val = "" } :: tokenize t
  | '-' :: t -> { kind = MINUS; text = "-"; lit_val = "" } :: tokenize t
  | '*' :: t -> { kind = STAR; text = "*"; lit_val = "" } :: tokenize t
  | '/' :: t -> { kind = SLASH; text = "/"; lit_val = "" } :: tokenize t
  | '>' :: t -> { kind = GT; text = ">"; lit_val = "" } :: tokenize t
  | '<' :: t -> { kind = LT; text = "<"; lit_val = "" } :: tokenize t

  (* numbers *)
  | c :: t when is_digit c || c = '-' ->
      let rec read_num acc = function
        | d :: rest when is_digit d || d = '.' || d = 'e' || d = '-' ->
            read_num (d :: acc) rest
        | rest ->
            (string_of_chars (List.rev acc), rest)
      in
      let n_str, rest = read_num [c] t in
      { kind = FLOAT (float_of_string n_str); text = n_str; lit_val = n_str }
      :: tokenize rest

  (* identifiers / keywords *)
  | c :: t when is_alpha c ->
      let rec read_id acc = function
        | d :: rest when is_alpha d || is_digit d ->
            read_id (d :: acc) rest
        | rest ->
            (string_of_chars (List.rev acc), rest)
      in

      let id, rest = read_id [c] t in

      let kind =
        match id with
        | "make"   -> MAKE
        | "body"   -> BODY
        | "force"  -> FORCE
        | "run"    -> RUN
        | "mass"   -> MASS
        | "pos"    -> POS
        | "vel"    -> VEL
        | "shape"  -> SHAPE
        | "steps"  -> STEPS
        | "dt"     -> DT
        | "circle" -> CIRCLE
        | "box"    -> BOX
        | "if"     -> IF
        | "lambda" -> LAMBDA
        | "var"    -> VAR
        | "time"   -> TIME
        | _ -> IDENT id
      in

      { kind; text = id; lit_val = "" } :: tokenize rest

  (* error *)
  | c :: t ->
      Printf.printf "Lexing Error: Illegal Character '%c'\n" c;
      tokenize t


(* Helper to get just the name of the kind *)
let kind_to_string = function
  | MAKE -> "MAKE"
  | BODY -> "BODY"
  | FORCE -> "FORCE"
  | RUN -> "RUN"
  | MASS -> "MASS"
  | POS -> "POS"
  | VEL -> "VEL"
  | SHAPE -> "SHAPE"
  | STEPS -> "STEPS"
  | DT -> "DT"
  | CIRCLE -> "CIRCLE" 
  | BOX -> "BOX"
  | IF -> "IF" 
  | LAMBDA -> "LAMBDA" 
  | VAR -> "VAR" 
  | TIME -> "TIME"
  | EQUALS -> "EQUALS" 
  | COMMA -> "COMMA" 
  | LPAREN -> "LPAREN" 
  | RPAREN -> "RPAREN" 
  | LBRACE -> "LBRACE" 
  | RBRACE -> "RBRACE"
  | PLUS -> "PLUS" 
  | MINUS -> "MINUS" 
  | STAR -> "STAR" 
  | SLASH -> "SLASH"
  | GT -> "GT" 
  | LT -> "LT" 
  | GE -> "GE" 
  | LE -> "LE" 
  | NE -> "NE"
  | IDENT _ -> "IDENT" 
  | FLOAT _ -> "FLOAT" 
  | EOF -> "EOF"


let rec print_tokens tok_list =
  match tok_list with
  | [] -> ""
  | {kind=EOF;_} :: _ -> "EOF"
  | tok :: rest ->
      let kind_str = kind_to_string tok.kind in
      kind_str ^ " " ^ tok.text ^ " " ^ tok.lit_val ^ "\n"
      ^ print_tokens rest
