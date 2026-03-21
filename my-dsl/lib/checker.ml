open Ast

(* new defined types *)
type severity = 
  | Error
  | Warning

type diagnostic = {
  severity : severity;
  msg : string
}

(* generate msg *)
let gen_error str = {severity=Error ; msg=str}
let gen_warn str = {severity=Warning ; msg=str}


(* names of defined bodies in prog *)
let body_names prog = List.map (fun b -> b.name) prog.bodies

(* cover all ident nodes in expr *)
let rec free_idents bound expr =
  match expr with
  | Float _ | Bool _ -> []
  | Ident s -> if List.mem s bound then [] else [s]
  | Logical (l, _, r) -> free_idents bound l @ free_idents bound r
  | Not e -> free_idents bound e
  | Unary (_, e) -> free_idents bound e
  | Binary (l, _, r) -> free_idents bound l @ free_idents bound r
  | Tuple (a, b) -> free_idents bound a @ free_idents bound b
  | BodyField (e, _) -> free_idents bound e
  | Component (e, _) -> free_idents bound e
  | Lambda (p1, p2, body) -> free_idents (p1 :: p2 :: bound) body
  | Call (f, args) -> free_idents bound f @ List.concat_map (free_idents bound) args

(* sub-expr *)
let rec sub_exprs expr = expr :: (
  match expr with
    | Binary (l, _, r) | Logical (l, _, r) | Tuple (l, r) -> sub_exprs l @ sub_exprs r
    | Unary (_, e) | Not e | BodyField (e, _) | Component (e, _) -> sub_exprs e
    | Lambda (_, _, body) -> sub_exprs body
    | Call (f, args) -> sub_exprs f @ List.concat_map sub_exprs args
    | _ -> []
  )

(* expr reachable from statement *)
(* nested if blocks will be handled later *)
let stmt_exprs = function
  | Assign (_, e) -> [e]
  | If (cond, _) -> [cond]

(* all expr in prog *)
let all_program_exprs prog =
  let body_exprs b =
    (match b.mass with Some e -> sub_exprs e | None -> [])
    @ sub_exprs b.pos
    @ (match b.vel with Some e -> sub_exprs e | None -> [])
    @ (match b.shape with
      | Circle e -> sub_exprs e
      | Rectangle (w, h) -> sub_exprs w @ sub_exprs h)
  in
  let force_exprs f = sub_exprs f.lambda in
  let run_exprs r =
    sub_exprs r.steps @ sub_exprs r.dt
    @ List.concat_map
        (fun s ->
          match s with
          | Assign (_, e) -> sub_exprs e
          | If (c, blk) ->
              sub_exprs c
              @ List.concat_map (fun s2 -> List.concat_map sub_exprs (stmt_exprs s2)) blk)
        r.body
  in
  List.concat_map body_exprs prog.bodies
  @ List.concat_map force_exprs prog.forces
  @ run_exprs prog.run

