open Ast
module StringSet = Set.Make (String)

type ty = TNum | TTuple | TBody | TBool | TUndefined | TUnknown

let string_of_ty = function
  | TNum -> "number"
  | TTuple -> "vector (tuple)"
  | TBody -> "body"
  | TBool -> "boolean"
  | TUndefined -> "undefined"
  | TUnknown -> "unknown"

let reserved_keywords =
  [
    (* DSL / simulation internals *)
    "if";
    "else";
    "while";
    "for";
    "def";
    "import";
    "return";
    "pygame";
    "screen";
    "clock";
    "event";
    "display";
    "draw";
    (* Python keywords *)
    "False";
    "None";
    "True";
    "and";
    "as";
    "assert";
    "async";
    "await";
    "break";
    "class";
    "continue";
    "del";
    "elif";
    "except";
    "finally";
    "from";
    "global";
    "in";
    "is";
    "lambda";
    "nonlocal";
    "not";
    "or";
    "pass";
    "raise";
    "try";
    "with";
    "yield";
    (* Python builtins commonly shadowed *)
    "print";
    "len";
    "range";
    "type";
    "list";
    "dict";
    "set";
    "int";
    "float";
    "str";
    "bool";
    "input";
    "open";
    "self";
    "super";
    (* pygame-specific names *)
    "Surface";
    "Rect";
    "Color";
    "sprite";
    "mixer";
    "font";
    "QUIT";
    "KEYDOWN";
    "KEYUP";
    "MOUSEBUTTONDOWN";
  ]

(* helper func *)
let concat_mapi f lst = List.concat (List.mapi f lst)

(* check if return type is tuple *)
let rec returns_tuple = function
  | Tuple _ -> true
  | IfExpr (_, t, e) -> returns_tuple t && returns_tuple e
  | _ -> false

(* new defined types *)
type severity = Error | Warning
type diagnostic = { severity : severity; msg : string }

(* generate msg *)
let gen_error str = { severity = Error; msg = str }
let gen_warn str = { severity = Warning; msg = str }

(* names of defined bodies in prog *)
let body_names prog = List.map (fun b -> b.name) prog.bodies
let body_set prog = StringSet.of_list (body_names prog)

let lookup env bodies x =
  if StringSet.mem x bodies then TBody
  else match Hashtbl.find_opt env x with Some t -> t | None -> TUndefined

let body_set (prog : program) : string list =
  List.map (fun (b : body) -> b.name) prog.bodies

let rec infer env bodies expr =
  match expr with
  | Float _ -> TNum
  | Bool _ -> TBool
  | Ident x -> lookup env bodies x
  | Tuple (e1, e2) ->
      let t1 = infer env bodies e1 in
      let t2 = infer env bodies e2 in
      if t1 = TUndefined || t2 = TUndefined then TUndefined
      else if t1 = TNum && t2 = TNum then TTuple
      else TUnknown
  | Unary (_, e) ->
      let t = infer env bodies e in
      if t = TUndefined then TUndefined else if t = TNum then TNum else TUnknown
  | Binary (l, op, r) -> (
      let t1 = infer env bodies l in
      let t2 = infer env bodies r in

      if t1 = TUndefined || t2 = TUndefined then TUndefined
      else
        match op with
        | Mul ->
            if t1 = TNum && t2 = TNum then TNum
            else if (t1 = TNum && t2 = TTuple) || (t1 = TTuple && t2 = TNum)
            then TTuple
            else TUnknown
        | Add | Sub ->
            if t1 = TNum && t2 = TNum then TNum
            else if t1 = TTuple && t2 = TTuple then TTuple
            else TUnknown
        | Div ->
            if t1 = TNum && t2 = TNum then TNum
            else if t1 = TTuple && t2 = TNum then TTuple
            else TUnknown
        | Gt | Lt | Ge | Le ->
            if t1 = TNum && t2 = TNum then TBool else TUnknown
        | Eq | Ne -> if t1 = t2 then TBool else TUnknown)
  | Logical (l, _, r) ->
      let t1 = infer env bodies l in
      let t2 = infer env bodies r in
      if t1 = TUndefined || t2 = TUndefined then TUndefined
      else if t1 = TBool && t2 = TBool then TBool
      else TUnknown
  | Not e ->
      let t = infer env bodies e in
      if t = TUndefined then TUndefined
      else if t = TBool then TBool
      else TUnknown
  | IfExpr (c, t, e) ->
      let tc = infer env bodies c in
      let tt = infer env bodies t in
      let te = infer env bodies e in
      if tc = TUndefined || tt = TUndefined || te = TUndefined then TUndefined
      else if tc = TBool && tt = te then tt
      else TUnknown
  | Component (e, _) ->
      let t = infer env bodies e in
      if t = TUndefined then TUndefined
      else if t = TTuple then TNum
      else TUnknown
  | BodyField (e, field) ->
      let t = infer env bodies e in
      if t = TUndefined then TUndefined
      else if t = TBody then
        match field with Pos | Vel -> TTuple | Mass -> TNum
      else TUnknown
  | Lambda _ -> TUnknown

(* cover all ident nodes in expr *)
let rec free_idents bound expr =
  match expr with
  | Float _ | Bool _ -> []
  | Ident s -> if List.mem s bound then [] else [ s ]
  | Logical (l, _, r) -> free_idents bound l @ free_idents bound r
  | Not e -> free_idents bound e
  | Unary (_, e) -> free_idents bound e
  | Binary (l, _, r) -> free_idents bound l @ free_idents bound r
  | Tuple (a, b) -> free_idents bound a @ free_idents bound b
  | BodyField (e, _) -> free_idents bound e
  | Component (e, _) -> free_idents bound e
  | Lambda (p1, p2, body) -> free_idents (p1 :: p2 :: bound) body
  | IfExpr (c, t, e) ->
      free_idents bound c @ free_idents bound t @ free_idents bound e

(* sub-expr *)
let rec sub_exprs expr =
  expr
  ::
  (match expr with
  | Binary (l, _, r) | Logical (l, _, r) | Tuple (l, r) ->
      sub_exprs l @ sub_exprs r
  | Unary (_, e) | Not e | BodyField (e, _) | Component (e, _) -> sub_exprs e
  | IfExpr (c, t, e) -> sub_exprs c @ sub_exprs t @ sub_exprs e
  | Lambda (_, _, body) -> sub_exprs body
  | _ -> [])

(* expr reachable from statement *)
let rec stmt_exprs = function
  | Assign (_, e) -> [ e ]
  | If (cond, blk) -> cond :: List.concat_map stmt_exprs blk

(* all expr in prog *)
let all_program_exprs prog =
  let body_exprs b =
    (match b.mass with Some e -> sub_exprs e | None -> [])
    @ sub_exprs b.pos
    @ (match b.vel with Some e -> sub_exprs e | None -> [])
    @
    match b.shape with
    | Circle e -> sub_exprs e
    | Rectangle (w, h) -> sub_exprs w @ sub_exprs h
  in

  let force_exprs f = sub_exprs f.lambda in

  let global_exprs =
    List.concat_map
      (fun s -> List.concat_map sub_exprs (stmt_exprs s))
      prog.globals
  in

  let run_exprs r =
    sub_exprs r.steps @ sub_exprs r.dt
    @ List.concat_map (fun s -> List.concat_map sub_exprs (stmt_exprs s)) r.body
  in

  global_exprs
  @ List.concat_map body_exprs prog.bodies
  @ List.concat_map force_exprs prog.forces
  @ run_exprs prog.run

let check_expr_in_env env expr context_name =
  free_idents [] expr |> List.sort_uniq compare
  |> List.filter_map (fun id ->
      if List.mem id env then None
      else
        Some
          (gen_error
             (Printf.sprintf "%s: identifier '%s' used before declaration"
                context_name id)))

let check_globals prog =
  let bodies = body_names prog in
  let rec loop env stmts =
    match stmts with
    | [] -> []
    | Assign (name, e) :: rest ->
        let errs = check_expr_in_env (env @ bodies) e "global block" in
        errs @ loop (name :: env) rest
    | If _ :: rest -> loop env rest
  in
  loop [] prog.globals

let get_global_scope prog =
  let bodies = body_names prog in
  let globals =
    List.filter_map
      (function Assign (n, _) -> Some n | _ -> None)
      prog.globals
  in
  bodies @ globals

(* duplicate body names *)
let check_duplicate_bodies prog =
  let seen = Hashtbl.create (List.length prog.bodies) in
  List.filter_map
    (fun b ->
      if List.mem b.name reserved_keywords then
        Some
          (gen_error
             (Printf.sprintf "Invalid body name '%s': reserved keyword" b.name))
      else if Hashtbl.mem seen b.name then
        Some
          (gen_error
             (Printf.sprintf
                "Duplicate body declaration: '%s' is defined more than once"
                b.name))
      else (
        Hashtbl.add seen b.name ();
        None))
    prog.bodies

(* force targets reference to defined bodies *)
let check_force_targets prog =
  let known = body_names prog in
  let known_set =
    List.fold_left (fun acc b -> StringSet.add b acc) StringSet.empty known
  in

  concat_mapi
    (fun i f ->
      match f.targets with
      | None -> []
      | Some targets ->
          List.filter_map
            (fun t ->
              if StringSet.mem t known_set then None
              else
                Some
                  (gen_error
                     (Printf.sprintf
                        "Force #%d: target '%s' is not a declared body" (i + 1)
                        t)))
            targets)
    prog.forces

(* check force lambda *)
let check_force_lambdas env bodies prog =
  let g_scope = get_global_scope prog in

  concat_mapi
    (fun i f ->
      match f.lambda with
      | Lambda (p1, p2, body_expr) ->
          let param_errs =
            if List.mem p1 reserved_keywords then
              [
                gen_error
                  (Printf.sprintf
                     "Force #%d: invalid parameter name '%s' (reserved keyword)"
                     (i + 1) p1);
              ]
            else []
          in

          (* identifier existence *)
          let scope = p1 :: p2 :: g_scope in
          let undef_errs =
            check_expr_in_env scope body_expr
              (Printf.sprintf "Force #%d" (i + 1))
          in

          (* TYPE CHECK *)
          let local_env = Hashtbl.copy env in
          Hashtbl.replace local_env p1 TBody;
          Hashtbl.replace local_env p2 TBody;
          Hashtbl.replace local_env "time" TNum;

          let type_errs =
            let t_body = infer local_env bodies body_expr in
            if undef_errs <> [] then []
            else if t_body = TTuple || t_body = TUndefined then []
              (* Bypass if undefined *)
            else
              [
                gen_error
                  (Printf.sprintf "Force #%d: must return (num, num)" (i + 1));
              ]
          in

          param_errs @ undef_errs @ type_errs
      | _ -> [ gen_error (Printf.sprintf "Force #%d: expected lambda" (i + 1)) ])
    prog.forces

(* run block *)
let check_run_block prog =
  let bodies = body_set prog in

  let is_known env id = Hashtbl.mem env id || StringSet.mem id bodies in

  let check_expr env expr =
    free_idents [] expr |> List.sort_uniq compare
    |> List.filter_map (fun id ->
        if is_known env id then None
        else
          Some
            (gen_error
               (Printf.sprintf
                  "run block: identifier '%s' used before it was declared" id)))
  in

  let rec check_stmts (env : (string, ty) Hashtbl.t) stmts =
    match stmts with
    | [] -> ([], env)
    | Assign (name, expr) :: rest ->
        let name_err =
          if List.mem name reserved_keywords then
            [
              gen_error
                (Printf.sprintf
                   "run block: invalid variable name '%s' (reserved keyword)"
                   name);
            ]
          else []
        in

        let undef_errs = check_expr env expr in

        let t = infer env bodies expr in

        let type_err =
          if undef_errs = [] && t = TUnknown then
            [
              gen_error
                (Printf.sprintf "run block: type error in assignment to '%s'"
                   name);
            ]
          else []
        in

        let new_env = Hashtbl.copy env in
        Hashtbl.replace new_env name t;

        let rest_errs, final_env = check_stmts new_env rest in
        (name_err @ undef_errs @ type_err @ rest_errs, final_env)
    | If (cond, block) :: rest ->
        let cond_undef_errs = check_expr env cond in
        let t_cond = infer env bodies cond in

        (* 4. Only check for "Boolean" if the variables actually existed *)
        let cond_type_err =
          if cond_undef_errs = [] && t_cond <> TBool && t_cond <> TUndefined
          then [ gen_error "run block: if condition must be boolean" ]
          else []
        in

        let type_warn =
          match cond with
          | Float _ -> [ gen_warn "run block: if-condition is a float literal" ]
          | _ -> []
        in

        (* Check internal block (scoped) and rest of program *)
        let block_errs, _ = check_stmts (Hashtbl.copy env) block in
        let rest_errs, final_env = check_stmts env rest in

        ( cond_undef_errs @ cond_type_err @ type_warn @ block_errs @ rest_errs,
          final_env )
  in

  (* Initialize with globals and built-ins *)
  let env = Hashtbl.create 32 in
  Hashtbl.replace env "time" TNum;
  List.iter
    (function
      | Assign (n, e) -> Hashtbl.replace env n (infer env bodies e) | _ -> ())
    prog.globals;

  let errs, _ = check_stmts env prog.run.body in
  errs

(* div-zero check *)
let check_div_zero_in_expr expr =
  List.filter_map
    (fun e ->
      match e with
      | Binary (_, Div, Float 0.0) ->
          Some (gen_error "Division by zero (literal 0.0) is not allowed")
      | _ -> None)
    (sub_exprs expr)

let check_all_div_zero prog =
  all_program_exprs prog
  |> List.concat_map check_div_zero_in_expr
  |> List.sort_uniq compare

(* window check *)
let check_window prog =
  let check name = function
    | Float v when v <= 0.0 ->
        [
          gen_error
            (Printf.sprintf "window: %s must be positive (got %g)" name v);
        ]
    | Float _ -> []
    | _ ->
        [ gen_error (Printf.sprintf "window: %s must be a float value" name) ]
  in
  check "width" prog.window.width @ check "height" prog.window.height

(* shape checks *)
let check_shape_dims env bodies prog =
  List.concat_map
    (fun b ->
      let check_dim name e =
        let t = infer env bodies e in
        if t = TUndefined then [] (* Bypass if undefined *)
        else if t <> TNum then
          [
            gen_error
              (Printf.sprintf "Body '%s': %s must be numeric" b.name name);
          ]
        else
          match e with
          | Float v when v <= 0.0 ->
              [
                gen_error
                  (Printf.sprintf "Body '%s': %s must be positive" b.name name);
              ]
          | _ -> []
      in
      match b.shape with
      | Circle r -> check_dim "radius" r
      | Rectangle (w, h) -> check_dim "width" w @ check_dim "height" h)
    prog.bodies

let check_body_scopes prog =
  let g_scope = get_global_scope prog in
  List.concat_map
    (fun b ->
      let ctx = Printf.sprintf "Body '%s'" b.name in
      let check e = check_expr_in_env g_scope e ctx in

      let mass_err = match b.mass with Some e -> check e | None -> [] in
      let pos_err = check b.pos in
      let vel_err = match b.vel with Some e -> check e | None -> [] in
      let shape_err =
        match b.shape with
        | Circle r -> check r
        | Rectangle (w, h) -> check w @ check h
      in
      mass_err @ pos_err @ vel_err @ shape_err)
    prog.bodies

(* mass checks *)
let check_body_mass env bodies prog =
  List.concat_map
    (fun b ->
      match (b.body_type, b.mass) with
      | Dynamic, None ->
          [
            gen_warn
              (Printf.sprintf "Body '%s': dynamic body has no mass" b.name);
          ]
      | Dynamic, Some e -> (
          let t = infer env bodies e in
          if t = TUndefined then [] (* Bypass if undefined *)
          else if t <> TNum then
            [
              gen_error
                (Printf.sprintf "Body '%s': mass must be numeric" b.name);
            ]
          else
            match e with
            | Float m when m <= 0.0 ->
                [
                  gen_error
                    (Printf.sprintf "Body '%s': mass must be positive" b.name);
                ]
            | _ -> [])
      | Static, Some _ ->
          [
            gen_warn
              (Printf.sprintf "Body '%s': static body mass is ignored" b.name);
          ]
      | Static, None -> [])
    prog.bodies
(* Get all names available in the global scope *)

(* check pos and vel are flat 2D float tuples *)
let check_body_vectors env bodies prog =
  List.concat_map
    (fun b ->
      let check_field field_name expr =
        let t = infer env bodies expr in
        if t <> TTuple && t <> TUndefined then (* Bypass if undefined *)
          [
            gen_error
              (Printf.sprintf "Body '%s': %s must be a vector, but got %s"
                 b.name field_name (string_of_ty t));
          ]
        else []
      in
      let pos_errs = check_field "pos" b.pos in
      let vel_errs =
        match b.vel with Some v -> check_field "vel" v | None -> []
      in
      pos_errs @ vel_errs)
    prog.bodies

(* run param checks *)
let check_run_params prog =
  let steps_err =
    match prog.run.steps with
    | Float s when s <= 0.0 ->
        [
          gen_error (Printf.sprintf "run: 'steps' must be positive (got %g)" s);
        ]
    | Float _ -> []
    | _ -> [ gen_error "run: 'steps' must be a numeric value" ]
  in

  let dt_err =
    match prog.run.dt with
    | Float d when d <= 0.0 ->
        [ gen_error (Printf.sprintf "run: 'dt' must be positive (got %g)" d) ]
    | Float _ -> []
    | _ -> [ gen_error "run: 'dt' must be a float value" ]
  in

  steps_err @ dt_err

let check_empty_program prog =
  if prog.bodies = [] then
    [ gen_warn "Program declares no bodies — simulation will be empty" ]
  else []

(* no forces *)
let check_no_forces prog =
  if prog.forces = [] then
    [
      gen_warn
        "Program declares no forces — bodies will move with constant velocity";
    ]
  else []

let check_global_reserved prog =
  List.filter_map
    (function
      | Assign (name, _) ->
          if List.mem name reserved_keywords then
            Some
              (gen_error
                 (Printf.sprintf
                    "Invalid global variable '%s': reserved keyword" name))
          else None
      | _ -> None)
    prog.globals

(* all checks *)
let analyse prog =
  let bodies = body_set prog in
  let env : (string, ty) Hashtbl.t = Hashtbl.create 32 in

  (* initialize globals *)
  List.iter
    (function
      | Assign (x, e) ->
          let t = infer env bodies e in
          Hashtbl.replace env x t
      | _ -> ())
    prog.globals;
  let global_type_errors =
    List.concat_map
      (function
        | Assign (x, e) ->
            let undef = check_expr_in_env (get_global_scope prog) e "global" in

            if undef <> [] then undef (* 🔥 stop here if undefined identifiers *)
            else
              let t = infer env bodies e in
              Hashtbl.replace env x t;
              if t = TUnknown then
                [
                  gen_error
                    (Printf.sprintf "Global '%s': type mismatch in expression" x);
                ]
              else []
        | _ -> [])
      prog.globals
  in

  let checks =
    [
      check_window;
      check_empty_program;
      check_no_forces;
      (fun _ -> global_type_errors);
      check_body_scopes;
      (fun p -> check_force_lambdas env bodies p);
      check_force_targets;
      check_duplicate_bodies;
      (fun p -> check_shape_dims env bodies p);
      (fun p -> check_body_mass env bodies p);
      (fun p -> check_body_vectors env bodies p);
      check_run_params;
      check_run_block;
      check_all_div_zero;
      check_global_reserved;
    ]
  in

  let all = List.concat_map (fun f -> f prog) checks in
  List.partition (fun d -> d.severity = Error) all

(* print helpers *)
let p_diagnostic d =
  let prefix =
    match d.severity with
    | Error -> "\027[31mERROR\027[0m"
    | Warning -> "\027[33mWARN\027[0m"
  in
  Printf.sprintf "[%s] %s" prefix d.msg

let p_result (errors, warnings) =
  match (errors, warnings) with
  | [], [] -> "\027[32mStatic analysis passed — no issues found.\027[0m"
  | _ ->
      let lines =
        List.map p_diagnostic errors @ List.map p_diagnostic warnings
      in
      Printf.sprintf "%d error(s), %d warning(s):\n%s" (List.length errors)
        (List.length warnings) (String.concat "\n" lines)
