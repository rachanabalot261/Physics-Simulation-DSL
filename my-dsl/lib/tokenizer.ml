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
  | EOF

type token = { kind : token_kind; text : string; lit_val : string }

(* helper functions *)

let is_alpha c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c = '_'
let is_digit c = c >= '0' && c <= '9'
let string_of_chars chars = String.concat "" (List.map (String.make 1) chars)

(* lexer *)

let rec tokenize chars =
  match chars with
  | [] -> [ { kind = EOF; text = ""; lit_val = "" } ]
  (* whitespace *)
  | (' ' | '\n' | '\r' | '\t') :: t -> tokenize t
  (* comments *)
  | '#' :: t ->
      let rec skip_comment = function
        | '\n' :: rest -> tokenize rest
        | [] -> [ { kind = EOF; text = ""; lit_val = "" } ]
        | _ :: rest -> skip_comment rest
      in
      skip_comment t
  (* two-character operators *)
  | '>' :: '=' :: t -> { kind = GE; text = ">="; lit_val = "" } :: tokenize t
  | '<' :: '=' :: t -> { kind = LE; text = "<="; lit_val = "" } :: tokenize t
  | '!' :: '=' :: t -> { kind = NE; text = "!="; lit_val = "" } :: tokenize t
  | '=' :: '=' :: t ->
      { kind = EQUALS; text = "=="; lit_val = "" } :: tokenize t
  (* symbols *)
  | '{' :: t -> { kind = LBRACE; text = "{"; lit_val = "" } :: tokenize t
  | '}' :: t -> { kind = RBRACE; text = "}"; lit_val = "" } :: tokenize t
  | '(' :: t -> { kind = LPAREN; text = "("; lit_val = "" } :: tokenize t
  | ')' :: t -> { kind = RPAREN; text = ")"; lit_val = "" } :: tokenize t
  | '=' :: t -> { kind = ASSIGN; text = "="; lit_val = "" } :: tokenize t
  | ',' :: t -> { kind = COMMA; text = ","; lit_val = "" } :: tokenize t
  (* operators *)
  | '+' :: t -> { kind = PLUS; text = "+"; lit_val = "" } :: tokenize t
  | '-' :: t -> { kind = MINUS; text = "-"; lit_val = "" } :: tokenize t
  | '*' :: t -> { kind = STAR; text = "*"; lit_val = "" } :: tokenize t
  | '/' :: t -> { kind = SLASH; text = "/"; lit_val = "" } :: tokenize t
  | '^' :: t -> { kind = POW; text = "^"; lit_val = "" } :: tokenize t
  | '>' :: t -> { kind = GT; text = ">"; lit_val = "" } :: tokenize t
  | '<' :: t -> { kind = LT; text = "<"; lit_val = "" } :: tokenize t
  | '.' :: t -> { kind = DOT; text = "."; lit_val = "" } :: tokenize t
  (* numbers *)
  | c :: t when is_digit c ->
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
      let value =
        try float_of_string n_str
        with Failure _ -> failwith ("Invalid literal: " ^ n_str)
      in
      { kind = FLOAT value; text = n_str; lit_val = n_str } :: tokenize rest
  (* strings *)
  | '"' :: t ->
      let rec read_str acc = function
        | '"' :: rest -> (string_of_chars (List.rev acc), rest)
        | [] -> failwith "Unterminated string"
        | '\\' :: 'n' :: rest -> read_str ('\n' :: acc) rest
        | '\\' :: 't' :: rest -> read_str ('\t' :: acc) rest
        | '\\' :: '"' :: rest -> read_str ('"' :: acc) rest
        | '\\' :: '\\' :: rest -> read_str ('\\' :: acc) rest
        | c :: rest -> read_str (c :: acc) rest
      in
      let s, rest = read_str [] t in
      { kind = STRING s; text = s; lit_val = s } :: tokenize rest
  (* identifiers / keywords *)
  | c :: t when is_alpha c || c = '_' ->
      let rec read_id acc = function
        | d :: rest when is_alpha d || is_digit d || d = '_' ->
            read_id (d :: acc) rest
        | rest -> (string_of_chars (List.rev acc), rest)
      in

      let id, rest = read_id [ c ] t in

      let kind =
        match id with
        | "and" -> AND
        | "or" -> OR
        | "not" -> NOT
        | "body" -> BODY
        | "force" -> FORCE
        | "run" -> RUN
        | "mass" -> MASS
        | "pos" -> POS
        | "vel" -> VEL
        | "shape" -> SHAPE
        | "steps" -> STEPS
        | "dt" -> DT
        | "circle" -> CIRCLE
        | "box" -> BOX
        | "if" -> IF
        | "then" -> THEN
        | "else" -> ELSE
        | "time" -> TIME
        | "targets" -> TARGETS
        | "hastag" -> HASTAG
        | "target_tags" -> TARGET_TAGS
        | "tags" -> TAGS
        | "restitution" -> RESTITUTION
        | "print" -> PRINT
        | "foreach" -> FOREACH
        | "oncollision" -> ONCOLLISION
        | "impulse" -> IMPULSE
        | "mag" -> MAGNITUDE
        | "polar_to_rec" -> POLAR_TO_REC
        | "rec_to_polar" -> REC_TO_POLAR
        | _ -> IDENT id
      in

      { kind; text = id; lit_val = "" } :: tokenize rest
  (* error *)
  | _ -> failwith "Error"

(* Helper to get just the name of the kind *)
let kind_to_string = function
  | AND -> "AND"
  | OR -> "OR"
  | NOT -> "NOT"
  | ASSIGN -> "ASSIGN"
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
  | THEN -> "THEN"
  | ELSE -> "ELSE"
  | TIME -> "TIME"
  | TARGETS -> "TARGETS"
  | TARGET_TAGS -> "TARGET_TAGS"
  | HASTAG -> "HASTAG"
  | TAGS -> "TAGS"
  | RESTITUTION -> "RESTITUTION"
  | FOREACH -> "FOREACH"
  | ONCOLLISION -> "ONCOLLISION"
  | IMPULSE -> "IMPULSE"
  | MAGNITUDE -> "MAGNITUDE"
  | POLAR_TO_REC -> "POLAR_TO_REC"
  | REC_TO_POLAR -> "REC_TO_POLAR"
  | POW -> "POW"
  | PRINT -> "PRINT"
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
  | DOT -> "DOT"
  | GT -> "GT"
  | LT -> "LT"
  | GE -> "GE"
  | LE -> "LE"
  | NE -> "NE"
  | IDENT _ -> "IDENT"
  | FLOAT _ -> "FLOAT"
  | STRING _ -> "STRING"
  | EOF -> "EOF"

let rec print_tokens tok_list =
  match tok_list with
  | [] -> ""
  | { kind = EOF; _ } :: _ -> "EOF"
  | tok :: rest ->
      let kind_str = kind_to_string tok.kind in
      kind_str ^ " " ^ tok.text ^ " " ^ tok.lit_val ^ "\n" ^ print_tokens rest
