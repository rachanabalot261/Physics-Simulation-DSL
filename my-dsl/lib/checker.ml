open Ast
module StringSet = Set.Make (String)

(* helper func *)
let concat_mapi f lst = List.concat (List.mapi f lst)

(* helper: check if expr is numeric-like *)
let rec is_numeric_expr = function
  | Float _ -> true
  | Ident _ -> true (* assume variables like b.mass etc. resolve to numbers *)
  | BodyField (_, _) -> true
  | Component (_, _) -> true
  | Unary (_, e) -> is_numeric_expr e
  | Binary (l, op, r) ->
      let is_math =
        match op with Add | Sub | Mul | Div -> true | _ -> false
      in
      is_math && is_numeric_expr l && is_numeric_expr r
  | _ -> false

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
  let built_ins = [ "time" ] in
  (* We don't have access to body names here easily, 
     so we pass them in through the 'env' *)
  free_idents [] expr |> List.sort_uniq compare
  |> List.filter_map (fun id ->
      if List.mem id env || List.mem id built_ins then None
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
  bodies @ globals @ [ "time" ]

(* duplicate body names *)
let check_duplicate_bodies prog =
  let seen = Hashtbl.create (List.length prog.bodies) in
  List.filter_map
    (fun b ->
      if Hashtbl.mem seen b.name then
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
let check_force_lambdas prog =
  let g_scope = get_global_scope prog in
  concat_mapi
    (fun i f ->
      match f.lambda with
      | Lambda (p1, p2, body_expr) ->
          (* 1. Check for undefined variables using (Params + Globals) *)
          let scope = p1 :: p2 :: g_scope in
          let undef_errs =
            check_expr_in_env scope body_expr
              (Printf.sprintf "Force #%d" (i + 1))
          in

          (* 2. Existing structure check (Tuple check) *)
          let type_errs =
            if returns_tuple body_expr then []
            else
              [
                gen_error
                  (Printf.sprintf "Force #%d: must return a 2D vector (tuple)"
                     (i + 1));
              ]
          in
          undef_errs @ type_errs
      | _ -> [ gen_error (Printf.sprintf "Force #%d: expected lambda" (i + 1)) ])
    prog.forces

(* run block *)
let check_run_block prog =
  let built_ins = [ "time" ] in
  let bodies = body_names prog in

  let is_known env id =
    List.mem id env || List.mem id built_ins || List.mem id bodies
  in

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

  let rec check_stmts env stmts =
    match stmts with
    | [] -> ([], env)
    | Assign (name, expr) :: rest ->
        let errs = check_expr env expr in

        (* let reuse_warn =
          if not (is_known env name) then
            [
              gen_warn
                (Printf.sprintf
                   "run block: '%s' assigned without 'var'; treating as new \
                    declaration"
                   name);
            ]
          else []
        in *)
        let rest_errs, final_env = check_stmts (name :: env) rest in
        (errs @ rest_errs, final_env)
    | If (cond, block) :: rest ->
        let cond_errs = check_expr env cond in

        let type_warn =
          match cond with
          | Float _ ->
              [
                gen_warn
                  "run block: if-condition is a float literal — did you mean a \
                   comparison?";
              ]
          | _ -> []
        in

        let block_errs, block_env = check_stmts env block in
        let rest_errs, final_env = check_stmts block_env rest in

        (cond_errs @ type_warn @ block_errs @ rest_errs, final_env)
  in

  let global_names =
    List.filter_map
      (function Assign (n, _) -> Some n | _ -> None)
      prog.globals
  in
  let errs, _ = check_stmts global_names prog.run.body in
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
let check_shape_dims prog =
  List.concat_map
    (fun b ->
      let check_dim name e =
        if not (is_numeric_expr e) then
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
let check_body_mass prog =
  List.concat_map
    (fun b ->
      match (b.body_type, b.mass) with
      | Dynamic, None ->
          [
            gen_warn
              (Printf.sprintf "Body '%s': dynamic body has no mass" b.name);
          ]
      | Dynamic, Some e -> (
          if not (is_numeric_expr e) then
            [
              gen_error
                (Printf.sprintf "Body '%s': mass must be a numeric expression"
                   b.name);
            ]
          else
            match e with
            | Float m when m <= 0.0 ->
                [
                  gen_error
                    (Printf.sprintf "Body '%s': mass must be positive" b.name);
                ]
            | _ -> []
            (* Identifiers are allowed and assumed valid if check_body_scopes passed *)
          )
      | Static, Some _ ->
          [
            gen_warn
              (Printf.sprintf "Body '%s': static body mass is ignored" b.name);
          ]
      | Static, None -> [])
    prog.bodies

(* Get all names available in the global scope *)

(* check pos and vel are flat 2D float tuples *)
let check_body_vectors prog =
  List.concat_map
    (fun b ->
      let check_vec field expr =
        match expr with
        | Tuple (e1, e2) ->
            let errs = [] in
            let errs =
              if is_numeric_expr e1 then errs
              else
                errs
                @ [
                    gen_error
                      (Printf.sprintf
                         "Body '%s': %s x-component must be numeric" b.name
                         field);
                  ]
            in
            let errs =
              if is_numeric_expr e2 then errs
              else
                errs
                @ [
                    gen_error
                      (Printf.sprintf
                         "Body '%s': %s y-component must be numeric" b.name
                         field);
                  ]
            in
            (* reject nested tuples explicitly *)
            let errs =
              match e1 with
              | Tuple _ ->
                  errs
                  @ [
                      gen_error
                        (Printf.sprintf
                           "Body '%s': %s x-component must not be a tuple"
                           b.name field);
                    ]
              | _ -> errs
            in
            let errs =
              match e2 with
              | Tuple _ ->
                  errs
                  @ [
                      gen_error
                        (Printf.sprintf
                           "Body '%s': %s y-component must not be a tuple"
                           b.name field);
                    ]
              | _ -> errs
            in
            errs
        | _ ->
            [
              gen_error
                (Printf.sprintf "Body '%s': %s must be a 2D tuple (x, y)" b.name
                   field);
            ]
      in
      check_vec "pos" b.pos
      @ match b.vel with Some v -> check_vec "vel" v | None -> [])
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

(* all checks *)
let analyse prog =
  let checks =
    [
      check_window;
      check_globals;
      check_body_scopes;
      check_force_lambdas;
      check_force_targets;
      check_duplicate_bodies;
      check_shape_dims;
      check_body_mass;
      check_body_vectors;
      check_run_params;
      check_run_block;
      check_all_div_zero;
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
