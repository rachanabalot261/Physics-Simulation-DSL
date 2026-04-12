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
        with Failure _ ->
          failwith
            (Printf.sprintf
               "Lexer Error: '%s' is not a valid number. Check if you have \
                multiple decimal points or invalid characters in a numeric \
                value."
               n_str)
      in
      { kind = FLOAT value; text = n_str; lit_val = n_str } :: tokenize rest
  (* strings *)
  | '"' :: t ->
      let rec read_str acc = function
        | '"' :: rest -> (string_of_chars (List.rev acc), rest)
        | [] ->
            let partial = string_of_chars (List.rev acc) in
            failwith
              (Printf.sprintf
                 "Lexer Error: The string starting with \"%s\" was never \
                  closed with a double quote (\")."
                 partial)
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

      let tok =
        match id with
        | "true" -> { kind = BOOL true; text = id; lit_val = "true" }
        | "false" -> { kind = BOOL false; text = id; lit_val = "false" }
        | "and" -> { kind = AND; text = id; lit_val = "" }
        | "or" -> { kind = OR; text = id; lit_val = "" }
        | "not" -> { kind = NOT; text = id; lit_val = "" }
        | "body" -> { kind = BODY; text = id; lit_val = "" }
        | "force" -> { kind = FORCE; text = id; lit_val = "" }
        | "run" -> { kind = RUN; text = id; lit_val = "" }
        | "mass" -> { kind = MASS; text = id; lit_val = "" }
        | "pos" -> { kind = POS; text = id; lit_val = "" }
        | "vel" -> { kind = VEL; text = id; lit_val = "" }
        | "shape" -> { kind = SHAPE; text = id; lit_val = "" }
        | "steps" -> { kind = STEPS; text = id; lit_val = "" }
        | "dt" -> { kind = DT; text = id; lit_val = "" }
        | "circle" -> { kind = CIRCLE; text = id; lit_val = "" }
        | "box" -> { kind = BOX; text = id; lit_val = "" }
        | "if" -> { kind = IF; text = id; lit_val = "" }
        | "then" -> { kind = THEN; text = id; lit_val = "" }
        | "else" -> { kind = ELSE; text = id; lit_val = "" }
        | "time" -> { kind = TIME; text = id; lit_val = "" }
        | "targets" -> { kind = TARGETS; text = id; lit_val = "" }
        | "hastag" -> { kind = HASTAG; text = id; lit_val = "" }
        | "target_tags" -> { kind = TARGET_TAGS; text = id; lit_val = "" }
        | "tags" -> { kind = TAGS; text = id; lit_val = "" }
        | "restitution" -> { kind = RESTITUTION; text = id; lit_val = "" }
        | "print" -> { kind = PRINT; text = id; lit_val = "" }
        | "foreach" -> { kind = FOREACH; text = id; lit_val = "" }
        | "oncollision" -> { kind = ONCOLLISION; text = id; lit_val = "" }
        | "impulse" -> { kind = IMPULSE; text = id; lit_val = "" }
        | "mag" -> { kind = MAGNITUDE; text = id; lit_val = "" }
        | "polar_to_rec" -> { kind = POLAR_TO_REC; text = id; lit_val = "" }
        | "rec_to_polar" -> { kind = REC_TO_POLAR; text = id; lit_val = "" }
        | _ -> { kind = IDENT id; text = id; lit_val = "" }
      in

      tok :: tokenize rest
  (* error *)
  | [] ->
      let partial = string_of_chars (List.rev acc) in
      failwith
        (Printf.sprintf
           "Lexer Error: The string starting with \"%s\" was never closed with \
            a double quote (\")."
           partial)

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
  | BOOL _ -> "BOOL"
  | EOF -> "EOF"

let rec print_tokens tok_list =
  match tok_list with
  | [] -> ""
  | { kind = EOF; _ } :: _ -> "EOF"
  | tok :: rest ->
      let kind_str = kind_to_string tok.kind in
      kind_str ^ " " ^ tok.text ^ " " ^ tok.lit_val ^ "\n" ^ print_tokens rest
