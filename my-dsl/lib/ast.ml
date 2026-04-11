(* -------------------------------------------------- *)
(* Binary operators                                   *)
(* -------------------------------------------------- *)
type binop = Add | Sub | Mul | Div | Gt | Lt | Ge | Le | Eq | Ne | Pow

(* -------------------------------------------------- *)
(* Unary operators                                    *)
(* -------------------------------------------------- *)
type unop = Neg | Posv

(* -------------------------------------------------- *)
(* Fields accessible on physics bodies                *)
(* -------------------------------------------------- *)
type body_field =
  | Mass
  | Pos
  | Vel
  | Radius
  | Width
  | Height
  | Force
  | Acceleration

(* -------------------------------------------------- *)
(* Vector component access                            *)
(* -------------------------------------------------- *)
type component = X | Y

(* -------------------------------------------------- *)
(* Logical Operators                                  *)
(* -------------------------------------------------- *)
type logop = And | Or

(* -------------------------------------------------- *)
(* Expressions                                        *)
(* -------------------------------------------------- *)
type expr =
  | Float of float
  | Str of string
  | Ident of string
  | Bool of bool
  | PropAccess of expr * string
  | HasTag of expr * expr
  | Logical of expr * logop * expr
  | Not of expr
  | Unary of unop * expr
  | Binary of expr * binop * expr
  | Tuple of expr * expr
  | BodyField of expr * body_field
  | Component of expr * component
  | IfExpr of expr * expr * expr
  | Lambda of string * string * expr
  | PolarToRec of expr 
  | RecToPolar of expr 
  | Magnitude of expr

(* -------------------------------------------------- *)
(* Shapes                                             *)
(* -------------------------------------------------- *)
type shape = Circle of expr | Rectangle of expr * expr

(* -------------------------------------------------- *)
(* Body type                                          *)
(* -------------------------------------------------- *)
type body_type = Dynamic | Static

(* -------------------------------------------------- *)
(* Body declaration                                   *)
(* -------------------------------------------------- *)
type body = {
  name : string;
  body_type : body_type;
  mass : expr option;
  pos : expr;
  vel : expr option;
  shape : shape;
  restitution : expr;
  tags : expr list;
  properties : (string * expr) list;
}

(* -------------------------------------------------- *)
(* Force declaration                                  *)
(* -------------------------------------------------- *)
type force = {
  lambda : expr;
  targets : string list option;
  target_tags : expr list option;
}

(* -------------------------------------------------- *)
(* Window configuration                               *)
(* -------------------------------------------------- *)
type window = { width : expr; height : expr }

(* -------------------------------------------------- *)
(* Statements                                         *)
(* -------------------------------------------------- *)
type stmt =
  | Assign of string * expr
  | PropAssign of expr * string * expr
  | If of expr * block * block option
  | Print of expr list
  | ForEach of string * expr option * block
  | Impulse of expr * expr
  | OnCollision of string * string * expr option * block

and block = stmt list

(* -------------------------------------------------- *)
(* Simulation run configuration                       *)
(* -------------------------------------------------- *)
type run = { steps : expr; dt : expr; body : block }

(* -------------------------------------------------- *)
(* Program                                            *)
(* -------------------------------------------------- *)
type program = {
  window : window;
  globals : stmt list;
  bodies : body list;
  forces : force list;
  run : run;
}
