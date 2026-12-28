(* The meaning of PhySim expressions, written down a second time: a direct
   evaluation in OCaml. The tests compare it with what the generated Python
   prints. *)

open My_dsl
open Ast

type value =
  | Num of float
  | Vec of float * float
  | Boolean of bool
  | Text of string
  | Body of string * (string * value) list * value list
(* its name, its fields and properties, its tags *)

(* no value: division by zero, a number that is too large, a wrong type *)
exception No_value

let num v = if Float.is_finite v then Num v else raise No_value

let vec x y =
  if Float.is_finite x && Float.is_finite y then Vec (x, y) else raise No_value

let length x y = ((x ** 2.0) +. (y ** 2.0)) ** 0.5

let rec eval env e =
  match e with
  | Float v -> num v
  | Str s -> Text s
  | Bool b -> Boolean b
  | Ident x -> List.assoc x env
  | Tuple (a, b) -> (
      match (eval env a, eval env b) with
      | Num x, Num y -> vec x y
      | _ -> raise No_value)
  | Unary (Posv, e) -> eval env e
  | Unary (Neg, e) -> (
      match eval env e with
      | Num v -> num (-.v)
      | Vec (x, y) -> vec (-.x) (-.y)
      | _ -> raise No_value)
  | Binary (l, op, r) -> binary op (eval env l) (eval env r)
  | Logical (l, And, r) -> if truth env l then eval env r else Boolean false
  | Logical (l, Or, r) -> if truth env l then Boolean true else eval env r
  | Not e -> Boolean (not (truth env e))
  | IfExpr (c, t, e) -> if truth env c then eval env t else eval env e
  | Component (e, c) -> (
      match (eval env e, c) with
      | Vec (x, _), X -> num x
      | Vec (_, y), Y -> num y
      | _ -> raise No_value)
  | Magnitude e -> (
      match eval env e with
      | Vec (x, y) -> num (length x y)
      | _ -> raise No_value)
  | PolarToRec e -> (
      match eval env e with
      | Vec (r, angle) -> vec (r *. cos angle) (r *. sin angle)
      | _ -> raise No_value)
  | RecToPolar e -> (
      match eval env e with
      | Vec (x, y) -> vec (length x y) (atan2 y x)
      | _ -> raise No_value)
  | BodyField (e, field) -> member env e (Checker.field_name field)
  | PropAccess (e, property) -> member env e property
  | HasTag (e, tag) -> (
      match (eval env e, eval env tag) with
      | Body (_, _, tags), tag -> Boolean (List.mem tag tags)
      | _ -> raise No_value)
  | Lambda _ -> raise No_value

and truth env e = match eval env e with Boolean b -> b | _ -> raise No_value

and member env e name =
  match eval env e with
  | Body (_, members, _) -> List.assoc name members
  | _ -> raise No_value

and binary op l r =
  match (l, op, r) with
  | Num a, Add, Num b -> num (a +. b)
  | Num a, Sub, Num b -> num (a -. b)
  | Num a, Mul, Num b -> num (a *. b)
  | Num a, Div, Num b -> num (a /. b)
  | Num a, Pow, Num b -> num (a ** b)
  | Vec (a, b), Add, Vec (c, d) -> vec (a +. c) (b +. d)
  | Vec (a, b), Sub, Vec (c, d) -> vec (a -. c) (b -. d)
  | Vec (a, b), Mul, Num k | Num k, Mul, Vec (a, b) -> vec (a *. k) (b *. k)
  | Vec (a, b), Div, Num k -> vec (a /. k) (b /. k)
  | Num a, Gt, Num b -> Boolean (a > b)
  | Num a, Lt, Num b -> Boolean (a < b)
  | Num a, Ge, Num b -> Boolean (a >= b)
  | Num a, Le, Num b -> Boolean (a <= b)
  | Body (a, _, _), Eq, Body (b, _, _) -> Boolean (a = b)
  | Body (a, _, _), Ne, Body (b, _, _) -> Boolean (a <> b)
  | a, Eq, b -> Boolean (a = b)
  | a, Ne, b -> Boolean (a <> b)
  | _ -> raise No_value

(* the values of the global variables and of the bodies before the first step *)
let start prog =
  let env =
    List.fold_left
      (fun env stmt ->
        match stmt with Assign (x, e) -> (x, eval env e) :: env | _ -> env)
      [] prog.globals
  in
  List.fold_left
    (fun env (b : body) ->
      let optional name = Option.map (fun e -> (name, eval env e)) in
      let shape =
        match b.shape with
        | Circle r -> [ ("radius", eval env r) ]
        | Rectangle (w, h) -> [ ("width", eval env w); ("height", eval env h) ]
      in
      let zero = Vec (0.0, 0.0) in
      let motion =
        Option.to_list (optional "mass" b.mass)
        @ Option.to_list (optional "vel" b.vel)
        @ [ ("mass", Num 0.0); ("vel", zero); ("force", zero); ("accel", zero) ]
      in
      let own = List.map (fun (p, e) -> (p, eval env e)) b.properties in
      let members = (("pos", eval env b.pos) :: shape) @ motion @ own in
      (b.name, Body (b.name, members, List.map (eval env) b.tags)) :: env)
    env prog.bodies

(* how the generated program prints a value *)
let print = function
  | Num v -> Printf.sprintf "%.3f" v
  | Vec (x, y) -> Printf.sprintf "[%.3f, %.3f]" x y
  | Boolean b -> string_of_bool b
  | Text s -> s
  | Body (name, _, _) -> name
