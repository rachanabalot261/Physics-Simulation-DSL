(* -------------------------------------------------- *)
(* Binary operators                                   *)
(* -------------------------------------------------- *)
type binop =
  | Add | Sub | Mul | Div
  | Gt  | Lt  | Ge  | Le
  | Eq  | Ne 

(* -------------------------------------------------- *)
(* Unary operators                                    *)
(* -------------------------------------------------- *)
type unop =
  | Neg
  | Posv

(* -------------------------------------------------- *)
(* Fields accessible on physics bodies                *)
(* -------------------------------------------------- *)
type body_field =
  | Mass
  | Pos
  | Vel

(* -------------------------------------------------- *)
(* Vector component access                            *)
(* -------------------------------------------------- *)
type component =
  | X
  | Y

(* -------------------------------------------------- *)
(* Logical Operators                                 *)
(* -------------------------------------------------- *)

type logop =
  | And
  | Or


(* -------------------------------------------------- *)
(* Expressions                                        *)
(* -------------------------------------------------- *)
type expr =
  | Float     of float
  | Ident     of string
  | Bool of bool
  | Logical of expr * logop * expr
  | Not of expr
  | Unary     of unop * expr
  | Binary    of expr * binop * expr
  | Tuple     of expr * expr
  | BodyField of expr * body_field
  | Component of expr * component
  | Lambda    of string * string * expr
  | Call      of expr * expr list

(* -------------------------------------------------- *)
(* Shapes                                             *)
(* -------------------------------------------------- *)
type shape =
  | Circle    of expr
  | Rectangle of expr * expr

(* -------------------------------------------------- *)
(* Body type                                          *)
(* -------------------------------------------------- *)
type body_type =
  | Dynamic
  | Static

(* -------------------------------------------------- *)
(* Body declaration                                   *)
(* -------------------------------------------------- *)
type body = {
  name      : string;
  body_type : body_type;

  mass : expr option;
  pos  : expr;
  vel  : expr option;

  shape : shape;
}

(* -------------------------------------------------- *)
(* Force declaration                                  *)
(* -------------------------------------------------- *)
type force = {
  lambda  : expr;
  targets : string list option;   
}

(* -------------------------------------------------- *)
(* Window configuration                               *)
(* -------------------------------------------------- *)
type window = {
  width  : expr;
  height : expr;
}

(* -------------------------------------------------- *)
(* Statements *)
(* -------------------------------------------------- *)
type stmt =
| Assign of string * expr
| If of expr * block

and block = stmt list

(* -------------------------------------------------- *)
(* Simulation run configuration                       *)
(* -------------------------------------------------- *)
type run = {
  steps : expr;
  dt    : expr;
  body : block;
}

(* -------------------------------------------------- *)
(* Program                                            *)
(* -------------------------------------------------- *)
type program = {
  window : window;
  bodies : body list;
  forces : force list;
  run    : run;
}
