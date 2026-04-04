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
  | RESTITUTION
  | TIME
  | FOR_BODY
  | ON_COLLISION
  | IMPULSE
  | MAGNITUDE
  | POLAR_TO_REC
  | REC_TO_POLAR
  | ASSIGNtype token_kind =
  | BODY | FORCE | RUN | MASS | POS | VEL | SHAPE | STEPS | DT | CIRCLE | BOX 
  | IF | THEN | ELSE | TARGETS | TIME | ASSIGN | AND | OR | NOT | COMMA 
  | LPAREN | RPAREN | LBRACE | RBRACE | DOT | PLUS | MINUS | STAR | SLASH | POW
  | GT | LT | GE | LE | NE | EQUALS | PRINT | FOREACH | IMPULSE | ONCOLLISION
  | RESTITUTION | TAGS | TARGET_TAGS | MAGNITUDE | POLAR_TO_REC | REC_TO_POLAR
  | IDENT of string | FLOAT of float | STRING of string | EOF

type token = { kind : token_kind; text : string; lit_val : string }

let is_alpha c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c = '_'
let is_digit c = c >= '0' && c <= '9'
let string_of_chars chars = String.concat "" (List.map (String.make 1) chars)

let rec tokenize chars =
  match chars with
  | [] -> [ { kind = EOF; text = ""; lit_val = "" } ]
  | (' ' | '\n' | '\r' | '\t') :: t -> tokenize t
  | '#' :: t ->
      let rec skip = function '\n'::r -> tokenize r | [] -> [{kind=EOF; text=""; lit_val=""}] | _::r -> skip r in skip t
  | '>'::'='::t -> {kind=GE; text=">="; lit_val=""} :: tokenize t
  | '<'::'='::t -> {kind=LE; text="<="; lit_val=""} :: tokenize t
  | '!'::'='::t -> {kind=NE; text="!="; lit_val=""} :: tokenize t
  | '='::'='::t -> {kind=EQUALS; text="=="; lit_val=""} :: tokenize t
  | '{'::t -> {kind=LBRACE; text="{"; lit_val=""} :: tokenize t
  | '}'::t -> {kind=RBRACE; text="}"; lit_val=""} :: tokenize t
  | '('::t -> {kind=LPAREN; text="("; lit_val=""} :: tokenize t
  | ')'::t -> {kind=RPAREN; text=")"; lit_val=""} :: tokenize t
  | '='::t -> {kind=ASSIGN; text="="; lit_val=""} :: tokenize t
  | ','::t -> {kind=COMMA; text=","; lit_val=""} :: tokenize t
  | '+'::t -> {kind=PLUS; text="+"; lit_val=""} :: tokenize t
  | '-'::t -> {kind=MINUS; text="-"; lit_val=""} :: tokenize t
  | '*'::t -> {kind=STAR; text="*"; lit_val=""} :: tokenize t
  | '/'::t -> {kind=SLASH; text="/"; lit_val=""} :: tokenize t
  | '^'::t -> {kind=POW; text="^"; lit_val=""} :: tokenize t
  | '>'::t -> {kind=GT; text=">"; lit_val=""} :: tokenize t
  | '<'::t -> {kind=LT; text="<"; lit_val=""} :: tokenize t
  | '.'::t -> {kind=DOT; text="."; lit_val=""} :: tokenize t
  | '"'::t ->
      let rec read_str acc = function 
        | '"'::r -> (string_of_chars (List.rev acc), r)
        | '\\'::'n'::r -> read_str ('\n'::acc) r
        | c::r -> read_str (c::acc) r
        | [] -> failwith "Unterminated string"
      in let s, r = read_str [] t in {kind=STRING s; text=s; lit_val=s} :: tokenize r
  | c::t when is_digit c ->
      let rec read_num acc = function 
        | d::r when is_digit d || d='.' -> read_num (d::acc) r 
        | ('e'|'E')::('+'|'-' as s)::d::r -> read_num (d::s::'e'::acc) r
        | r -> (string_of_chars (List.rev acc), r) 
      in let n, r = read_num [c] t in {kind=FLOAT (float_of_string n); text=n; lit_val=n} :: tokenize r
  | c::t when is_alpha c || c = '_' ->
      let rec read_id acc = function d::r when is_alpha d || is_digit d || d='_' -> read_id (d::acc) r | r -> (string_of_chars (List.rev acc), r) in
      let id, r = read_id [c] t in
      let k = match id with 
        | "and"->AND | "or"->OR | "not"->NOT | "body"->BODY | "force"->FORCE | "run"->RUN 
        | "mass"->MASS | "pos"->POS | "vel"->VEL | "shape"->SHAPE | "steps"->STEPS | "dt"->DT 
        | "circle"->CIRCLE | "box"->BOX | "if"->IF | "then"->THEN | "else"->ELSE | "time"->TIME 
        | "targets"->TARGETS | "restitution"->RESTITUTION | "tags"->TAGS | "target_tags"->TARGET_TAGS
        | "print"->PRINT | "foreach"->FOREACH | "impulse"->IMPULSE | "oncollision"->ONCOLLISION
        | "mag"->MAGNITUDE | "polar_to_rec"->POLAR_TO_REC | "rec_to_polar"->REC_TO_POLAR | _->IDENT id in
      {kind=k; text=id; lit_val=""} :: tokenize r
  | _ -> failwith "Lex error"

let kind_to_string = function 
  | AND->"AND" | OR->"OR" | NOT->"NOT" | ASSIGN->"ASSIGN" | BODY->"BODY" | FORCE->"FORCE" | RUN->"RUN" 
  | MASS->"MASS" | POS->"POS" | VEL->"VEL" | SHAPE->"SHAPE" | STEPS->"STEPS" | DT->"DT" | CIRCLE->"CIRCLE" 
  | BOX->"BOX" | IF->"IF" | THEN->"THEN" | ELSE->"ELSE" | TIME->"TIME" | TARGETS->"TARGETS" 
  | RESTITUTION->"RESTITUTION" | TAGS->"TAGS" | TARGET_TAGS->"TARGET_TAGS" | POW->"POW"
  | PRINT->"PRINT" | FOREACH->"FOREACH" | IMPULSE->"IMPULSE" | ONCOLLISION->"ONCOLLISION"
  | MAGNITUDE->"MAG" | POLAR_TO_REC->"POLAR_TO_REC" | REC_TO_POLAR->"REC_TO_POLAR"
  | EQUALS->"EQUALS" | COMMA->"COMMA" | LPAREN->"LPAREN" | RPAREN->"RPAREN" | LBRACE->"LBRACE" | RBRACE->"RBRACE" 
  | PLUS->"PLUS" | MINUS->"MINUS" | STAR->"STAR" | SLASH->"SLASH" | DOT->"DOT" | GT->"GT" | LT->"LT" 
  | GE->"GE" | LE->"LE" | NE->"NE" | IDENT _->"IDENT" | FLOAT _->"FLOAT" | STRING _->"STRING" | EOF->"EOF"

let rec print_tokens = function
  | [] -> ""
  | { kind = EOF; _ } :: _ -> "EOF"
  | tok :: rest -> (kind_to_string tok.kind) ^ " " ^ tok.text ^ "\n" ^ print_tokens rest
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
  | GT
  | LT
  | GE
  | LE
  | NE
  | EQUALS
  | PRINT
  | FOREACH
  | IMPULSE
  | ONCOLLISION
  | RESTITUTION
  | TAGS
  | TARGET_TAGS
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
  | '>' :: t -> { kind = GT; text = ">"; lit_val = "" } :: tokenize t
  | '<' :: t -> { kind = LT; text = "<"; lit_val = "" } :: tokenize t
  | '.' :: t -> { kind = DOT; text = "."; lit_val = "" } :: tokenize t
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
