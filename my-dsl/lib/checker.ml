open Ast
module StringSet = Set.Make (String)

(* 1. Added TStr to the type definition *)
type ty = TNum | TTuple | TBody | TBool | TStr | TUndefined | TUnknown

let string_of_ty = function
  | TNum -> "number"
  | TTuple -> "vector (tuple)"
  | TBody -> "body"
  | TBool -> "boolean"
  | TStr -> "string"
  | TUndefined -> "undefined"
  | TUnknown -> "unknown"

let reserved_keywords =
  [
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

let concat_mapi f lst = List.concat (List.mapi f lst)

let rec returns_tuple = function
  | Tuple _ -> true
  | IfExpr (_, t, e) -> returns_tuple t && returns_tuple e
  | _ -> false

type severity = Error | Warning
type diagnostic = { severity : severity; msg : string }

let gen_error str = { severity = Error; msg = str }
let gen_warn str = { severity = Warning; msg = str }

(* 2. Cleaned up body_set and body_names logic *)
let body_names prog = List.map (fun b -> b.name) prog.bodies
let get_body_set prog = StringSet.of_list (body_names prog)

let lookup env bodies x =
  if StringSet.mem x bodies then TBody
  else match Hashtbl.find_opt env x with Some t -> t | None -> TUndefined

let find_body prog name = List.find_opt (fun b -> b.name = name) prog.bodies

(* 3. Fixed infer to be exhaustive and handle Pow correctly *)
let rec infer env bodies prog expr =
  match expr with
  | Float _ -> TNum
  | Bool _ -> TBool
  | Str _ -> TStr
  | Ident x -> lookup env bodies x
  | Magnitude e ->
      let t = infer env bodies prog e in
      if t = TUndefined then TUndefined
      else if t = TTuple then TNum
      else TUnknown
  | PolarToRec e | RecToPolar e ->
      let t = infer env bodies prog e in
      if t = TUndefined then TUndefined
      else if t = TTuple then TTuple
      else TUnknown
  | Tuple (e1, e2) ->
      let t1 = infer env bodies prog e1 in
      let t2 = infer env bodies prog e2 in
      if t1 = TUndefined || t2 = TUndefined then TUndefined
      else if t1 = TNum && t2 = TNum then TTuple
      else TUnknown
  | Unary (_, e) ->
      let t = infer env bodies prog e in
      if t = TUndefined then TUndefined
      else if t = TNum then TNum
      else if t = TTuple then TTuple
      else TUnknown
  | Binary (e1, op, e2) -> (
      let t1 = infer env bodies prog e1 in
      let t2 = infer env bodies prog e2 in
      if t1 = TUndefined || t2 = TUndefined then TUndefined
      else
        match op with
        | Add | Sub ->
            if t1 = TNum && t2 = TNum then TNum
            else if t1 = TTuple && t2 = TTuple then TTuple
            else TUnknown
        | Mul ->
            if t1 = TNum && t2 = TNum then TNum
            else if (t1 = TNum && t2 = TTuple) || (t1 = TTuple && t2 = TNum)
            then TTuple
            else TUnknown
        | Div ->
            if t1 = TNum && t2 = TNum then TNum
            else if t1 = TTuple && t2 = TNum then TTuple
            else TUnknown
        | Pow -> if t1 = TNum && t2 = TNum then TNum else TUnknown
        | Gt | Lt | Ge | Le ->
            if t1 = TNum && t2 = TNum then TBool else TUnknown
        | Eq | Ne -> if t1 = t2 then TBool else TUnknown)
  | Logical (l, _, r) ->
      let t1 = infer env bodies prog l in
      let t2 = infer env bodies prog r in
      if t1 = TUndefined || t2 = TUndefined then TUndefined
      else if t1 = TBool && t2 = TBool then TBool
      else TUnknown
  | Not e ->
      let t = infer env bodies prog e in
      if t = TUndefined then TUndefined
      else if t = TBool then TBool
      else TUnknown
  | IfExpr (c, t, e) ->
      let tc = infer env bodies prog c in
      let tt = infer env bodies prog t in
      let te = infer env bodies prog e in
      if tc = TUndefined || tt = TUndefined || te = TUndefined then TUndefined
      else if tc = TBool && tt = te then tt
      else TUnknown
  | Component (e, _) ->
      let t = infer env bodies prog e in
      if t = TUndefined then TUndefined
      else if t = TTuple then TNum
      else TUnknown
  | BodyField (e, field) -> (
      let t = infer env bodies prog e in
      if t = TUndefined then TUndefined
      else if t <> TBody then TUnknown
      else
        match e with
        | Ident name ->
            if StringSet.mem name bodies then
              (* ✅ REAL DECLARED BODY *)
              match find_body prog name with
              | Some b -> (
                  match field with
                  | Pos | Vel -> TTuple
                  | Force | Acceleration -> (
                      match b.body_type with
                      | Dynamic -> TTuple
                      | Static -> TUnknown)
                  | Mass -> TNum
                  | Radius -> (
                      match b.shape with
                      | Circle _ -> TNum
                      | Rectangle _ -> TUnknown)
                  | Width | Height -> (
                      match b.shape with
                      | Rectangle _ -> TNum
                      | Circle _ -> TUnknown))
              | None -> TUnknown
            else if Hashtbl.mem env name then
              (* ✅ LAMBDA / LOCAL BODY VARIABLE *)
              match field with
              | Pos | Vel | Force | Acceleration -> TTuple
              | Mass | Radius | Width | Height -> TNum
            else
              (* ❌ UNDEFINED IDENTIFIER *)
              TUndefined
        | _ -> (
            (* expression returning body *)
            match field with
            | Pos | Vel | Force | Acceleration -> TTuple
            | Mass | Radius | Width | Height -> TNum))
  | PropAccess (e, prop) -> (
      let t_e = infer env bodies prog e in

      if t_e = TUndefined then TUndefined
      else if t_e <> TBody then TUnknown
      else
        match e with
        | Ident name when StringSet.mem name bodies -> (
            (* DIRECT BODY — look up declared property type *)
            match find_body prog name with
            | Some b -> (
                match List.assoc_opt prop b.properties with
                | Some expr ->
                    let t = infer env bodies prog expr in
                    if t = TUndefined then TUndefined else t
                | None -> TUndefined)
            | None -> TUnknown)
        | Ident name when Hashtbl.mem env name -> (
            (* LAMBDA / VARIABLE BODY — scan all declared bodies for this property
              and return its type if consistent, otherwise TNum as default *)
            let prop_types =
              List.filter_map
                (fun b ->
                  match List.assoc_opt prop b.properties with
                  | Some expr -> Some (infer env bodies prog expr)
                  | None -> None)
                prog.bodies
            in
            match prop_types with
            | [] ->
                TNum (* unknown custom prop on variable body: assume numeric *)
            | t :: rest ->
                if List.for_all (fun x -> x = t) rest then t else TNum)
        | _ ->
            (* VARIABLE BODY → no existence check *)
            TUndefined)
  | HasTag (e, tag) ->
      let t_body = infer env bodies prog e in
      let t_tag = infer env bodies prog tag in
      if t_body = TUndefined || t_tag = TUndefined then TUndefined
      else if t_body = TBody && t_tag <> TUnknown then TBool
      else TUnknown
  | Lambda _ -> TUnknown

(* 4. Fixed free_idents to be exhaustive *)
let rec free_idents bound expr =
  match expr with
  | Float _ | Bool _ | Str _ -> []
  | Ident s -> if List.mem s bound then [] else [ s ]
  | Logical (l, _, r) | Binary (l, _, r) | Tuple (l, r) ->
      free_idents bound l @ free_idents bound r
  | Not e | Unary (_, e) | BodyField (e, _) | Component (e, _) | Magnitude e ->
      free_idents bound e
  | PolarToRec e | RecToPolar e -> free_idents bound e
  | Lambda (p1, p2, body) -> free_idents (p1 :: p2 :: bound) body
  | IfExpr (c, t, e) ->
      free_idents bound c @ free_idents bound t @ free_idents bound e
  | PropAccess (e, _) -> free_idents bound e
  | HasTag (e, tag) -> free_idents bound e @ free_idents bound tag

let rec sub_exprs expr =
  expr
  ::
  (match expr with
  | Binary (l, _, r) | Logical (l, _, r) | Tuple (l, r) | HasTag (l, r) ->
      sub_exprs l @ sub_exprs r
  | Unary (_, e)
  | Not e
  | BodyField (e, _)
  | Component (e, _)
  | Magnitude e
  | PropAccess (e, _)
  | PolarToRec e
  | RecToPolar e ->
      sub_exprs e
  | IfExpr (c, t, e) -> sub_exprs c @ sub_exprs t @ sub_exprs e
  | Lambda (_, _, body) -> sub_exprs body
  | _ -> [])

let rec stmt_exprs = function
  | Assign (_, e) -> [ e ]
  | Print es -> es
  | Impulse (e1, e2) -> [ e1; e2 ]
  | If (cond, blk, else_blk) ->
      let e_exprs =
        match else_blk with
        | Some b -> List.concat_map stmt_exprs b
        | None -> []
      in
      cond :: (List.concat_map stmt_exprs blk @ e_exprs)
  | ForEach (_, cond_opt, blk) ->
      let cond_exprs = match cond_opt with Some e -> [ e ] | None -> [] in
      cond_exprs @ List.concat_map stmt_exprs blk
  | OnCollision (_, _, blk) -> List.concat_map stmt_exprs blk
  | PropAssign (body_expr, _, rhs) -> [ body_expr; rhs ]

let all_program_exprs prog =
  let body_exprs b =
    (match b.mass with Some e -> sub_exprs e | None -> [])
    @ sub_exprs b.pos
    @ (match b.vel with Some e -> sub_exprs e | None -> [])
    @ sub_exprs b.restitution
    @ (match b.shape with
      | Circle e -> sub_exprs e
      | Rectangle (w, h) -> sub_exprs w @ sub_exprs h)
    (* These MUST stay inside body_exprs where 'b' is defined *)
    @ List.concat_map (fun (_, e) -> sub_exprs e) b.properties
    @ List.concat_map sub_exprs b.tags
  in

  let force_exprs f =
    sub_exprs f.lambda
    @
    match f.target_tags with
    | Some es -> List.concat_map sub_exprs es
    | None -> []
  in

  let global_exprs =
    List.concat_map
      (fun s -> List.concat_map sub_exprs (stmt_exprs s))
      prog.globals
  in

  let run_exprs r =
    sub_exprs r.steps @ sub_exprs r.dt
    @ List.concat_map (fun s -> List.concat_map sub_exprs (stmt_exprs s)) r.body
  in

  (* This is the final assembly of all collected expressions *)
  global_exprs
  @ List.concat_map body_exprs prog.bodies
  @ List.concat_map force_exprs prog.forces
  @ run_exprs prog.run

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
    | _ :: rest -> loop env rest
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
          let scope = p1 :: p2 :: "dt" :: "time" :: g_scope in
          let undef_errs =
            check_expr_in_env scope body_expr
              (Printf.sprintf "Force #%d" (i + 1))
          in

          (* TYPE CHECK *)
          let local_env = Hashtbl.copy env in
          Hashtbl.replace local_env p1 TBody;
          Hashtbl.replace local_env "time" TNum;
          Hashtbl.replace local_env "dt" TNum;

          let type_errs =
            let t_body = infer local_env bodies prog body_expr in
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
  let body_list = body_names prog in
  let bodies = StringSet.of_list body_list in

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

        let t = infer env bodies prog expr in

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
    | If (cond, block, else_blk) :: rest ->
        (* Added the 3rd argument 'else_blk' *)
        let cond_undef_errs = check_expr env cond in
        let t_cond = infer env bodies prog cond in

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

        (* Check 'then' block, 'else' block (if it exists), and then the rest *)
        let then_errs, _ = check_stmts (Hashtbl.copy env) block in
        let else_errs =
          match else_blk with
          | Some b -> fst (check_stmts (Hashtbl.copy env) b)
          | None -> []
        in
        let rest_errs, final_env = check_stmts env rest in

        ( cond_undef_errs @ cond_type_err @ type_warn @ then_errs @ else_errs
          @ rest_errs,
          final_env )
    | Print es :: rest ->
        let errs =
          List.concat_map
            (fun e ->
              let undef_errs = check_expr env e in
              let t = infer env bodies prog e in
              let type_err =
                if undef_errs = [] && t = TUnknown then
                  [ gen_error "run block: type error in print expression" ]
                else []
              in
              undef_errs @ type_err)
            es
        in
        let rest_errs, final_env = check_stmts env rest in
        (errs @ rest_errs, final_env)
    | Impulse (target_expr, vec_expr) :: rest ->
        let target_errs = check_expr env target_expr in
        let target_type_err =
          let t = infer env bodies prog target_expr in
          if target_errs = [] && t <> TBody && t <> TUndefined then
            [ gen_error "run block: impulse target must be a body" ]
          else []
        in
        let vec_errs = check_expr env vec_expr in
        let type_err =
          let t = infer env bodies prog vec_expr in
          if t <> TTuple && t <> TUndefined then
            [ gen_error "run block: impulse vector must be a tuple (num, num)" ]
          else []
        in
        let rest_errs, final_env = check_stmts env rest in
        ( target_errs @ target_type_err @ vec_errs @ type_err @ rest_errs,
          final_env )
    | ForEach (v, cond_opt, blk) :: rest ->
        (* v is bound as TBody inside the block *)
        let inner_env = Hashtbl.copy env in
        Hashtbl.replace inner_env v TBody;
        let cond_errs =
          match cond_opt with
          | None -> []
          | Some cond ->
              let undef = check_expr inner_env cond in
              let type_err =
                if undef = [] then
                  let t = infer inner_env bodies prog cond in
                  if t <> TBool && t <> TUndefined then
                    [
                      gen_error
                        (Printf.sprintf
                           "for_body: condition must be boolean, got %s"
                           (string_of_ty t));
                    ]
                  else []
                else []
              in
              undef @ type_err
        in
        let blk_errs, _ = check_stmts inner_env blk in
        let rest_errs, final_env = check_stmts env rest in
        (cond_errs @ blk_errs @ rest_errs, final_env)
    | OnCollision (v1, v2, blk) :: rest ->
        (* v1, v2 must be of type body (either declared body or variable) *)
        let check_body_var v =
          match lookup env bodies v with
          | TBody -> []
          | TUndefined ->
              [
                gen_error (Printf.sprintf "on_collision: '%s' is not defined" v);
              ]
          | _ ->
              [
                gen_error (Printf.sprintf "on_collision: '%s' is not a body" v);
              ]
        in

        let body_errs = check_body_var v1 @ check_body_var v2 in

        (* NO new bindings *)
        let blk_errs, _ = check_stmts env blk in
        let rest_errs, final_env = check_stmts env rest in

        (body_errs @ blk_errs @ rest_errs, final_env)
    | PropAssign (body_expr, prop, rhs) :: rest ->
        let body_errs = check_expr env body_expr in
        let rhs_errs = check_expr env rhs in
        let protected =
          [
            "pos"; "vel"; "mass"; "radius"; "width"; "height"; "force"; "accel";
          ]
        in
        let protect_err =
          if List.mem prop protected then
            [
              gen_error
                (Printf.sprintf
                   "run block: cannot assign to read-only physics field '%s'"
                   prop);
            ]
          else []
        in
        let rest_errs, final_env = check_stmts env rest in
        (body_errs @ rhs_errs @ protect_err @ rest_errs, final_env)
  in

  (* Initialize with globals and built-ins *)
  let env = Hashtbl.create 32 in
  Hashtbl.replace env "time" TNum;
  Hashtbl.replace env "dt" TNum;
  List.iter
    (function
      | Assign (n, e) -> Hashtbl.replace env n (infer env bodies prog e)
      | _ -> ())
    prog.globals;

  let errs, _ = check_stmts env prog.run.body in
  errs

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
        let t = infer env bodies prog e in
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

let check_body_field_access prog =
  let find_body name = List.find_opt (fun b -> b.name = name) prog.bodies in

  all_program_exprs prog
  |> List.filter_map (fun expr ->
      match expr with
      | BodyField (Ident name, field) -> (
          match find_body name with
          | None -> None
          | Some b -> (
              match (field, b.shape, b.body_type) with
              (* shape errors *)
              | Radius, Rectangle _, _ ->
                  Some
                    (gen_error
                       (Printf.sprintf
                          "Body '%s': radius not allowed for rectangle" name))
              | Width, Circle _, _ | Height, Circle _, _ ->
                  Some
                    (gen_error
                       (Printf.sprintf
                          "Body '%s': width/height not allowed for circle" name))
              (* dynamic-only errors *)
              | Force, _, Static | Acceleration, _, Static ->
                  Some
                    (gen_error
                       (Printf.sprintf
                          "Body '%s': force/acceleration only allowed for \
                           dynamic bodies"
                          name))
              | _ -> None))
      | _ -> None)
  |> List.sort_uniq compare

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
      let rest_err = check b.restitution in
      let tags_err = List.concat_map (fun e -> check e) b.tags in
      let props_err = List.concat_map (fun (_, e) -> check e) b.properties in
      mass_err @ pos_err @ vel_err @ shape_err @ rest_err @ props_err @ tags_err)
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
          let t = infer env bodies prog e in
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

let check_body_restitution env bodies prog =
  List.concat_map
    (fun b ->
      let t = infer env bodies prog b.restitution in

      if t = TUndefined then [] (* bypass like others *)
      else if t <> TNum then
        [
          gen_error
            (Printf.sprintf "Body '%s': restitution must be numeric" b.name);
        ]
      else
        match b.restitution with
        | Float r when r < 0.0 || r > 1.0 ->
            [
              gen_error
                (Printf.sprintf "Body '%s': restitution must be between 0 and 1"
                   b.name);
            ]
        | _ -> [])
    prog.bodies

(* check pos and vel are flat 2D float tuples *)
let check_body_vectors env bodies prog =
  List.concat_map
    (fun b ->
      let check_field field_name expr =
        let t = infer env bodies prog expr in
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

let check_body_properties_types env bodies prog =
  List.concat_map
    (fun b ->
      List.filter_map
        (fun (name, e) ->
          let t = infer env bodies prog e in
          if t = TUnknown then
            Some
              (gen_error
                 (Printf.sprintf
                    "Body '%s': invalid expression in property '%s'" b.name name))
          else None)
        b.properties)
    prog.bodies

let check_body_tags_types env bodies prog =
  List.concat_map
    (fun b ->
      List.filter_map
        (fun e ->
          let t = infer env bodies prog e in
          if t = TUnknown then
            Some
              (gen_error
                 (Printf.sprintf "Body '%s': invalid expression in tag" b.name))
          else None)
        b.tags)
    prog.bodies

(* run param checks *)
let check_property_access env bodies prog =
  all_program_exprs prog
  |> List.filter_map (fun e ->
      match e with
      | PropAccess (obj, prop) -> (
          let t_obj = infer env bodies prog obj in

          if t_obj = TUndefined then None
          else if t_obj <> TBody then
            Some (gen_error "Property access on non-body expression")
          else
            match obj with
            | Ident name when StringSet.mem name bodies -> (
                (* ONLY check direct body *)
                match find_body prog name with
                | Some b ->
                    if List.exists (fun (p, _) -> p = prop) b.properties then
                      None
                    else
                      Some
                        (gen_error
                           (Printf.sprintf "Unknown property '%s' in body '%s'"
                              prop name))
                | None -> None)
            | _ -> None)
      | _ -> None)

(* Evaluate a compile-time constant numeric expression, or return None *)
let rec eval_const_num = function
  | Float f -> Some f
  | Unary (Neg, e) -> Option.map (fun v -> -.v) (eval_const_num e)
  | Unary (Posv, e) -> eval_const_num e
  | Binary (l, op, r) -> (
      match (eval_const_num l, eval_const_num r) with
      | Some lv, Some rv -> (
          match op with
          | Add -> Some (lv +. rv)
          | Sub -> Some (lv -. rv)
          | Mul -> Some (lv *. rv)
          | Div -> if rv <> 0.0 then Some (lv /. rv) else None
          | Pow -> Some (lv ** rv)
          | _ -> None)
      | _ -> None)
  | _ -> None

let check_run_params prog =
  let steps_err =
    match eval_const_num prog.run.steps with
    | Some s when s <= 0.0 ->
        [
          gen_error (Printf.sprintf "run: 'steps' must be positive (got %g)" s);
        ]
    | Some _ -> []
    | None -> [ gen_error "run: 'steps' must be a numeric value" ]
  in

  let dt_err =
    match eval_const_num prog.run.dt with
    | Some d when d <= 0.0 ->
        [ gen_error (Printf.sprintf "run: 'dt' must be positive (got %g)" d) ]
    | Some _ -> []
    | None -> [ gen_error "run: 'dt' must be a float value" ]
  in

  steps_err @ dt_err

let check_empty_program prog =
  if prog.bodies = [] then
    [ gen_warn "Program declares no bodies — simulation will be empty" ]
  else []

(* no forces *)
(* let check_no_forces prog =
  if prog.forces = [] then
    [
      gen_warn
        "Program declares no forces — bodies will move with constant velocity";
    ]
  else [] *)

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

(* set of read-only bodyfields *)
let protected_fields =
  [ "pos"; "vel"; "mass"; "radius"; "width"; "height"; "force"; "accel" ]

let check_prop_assigns prog =
  let body_set = get_body_set prog in
  let rec check_block stmts =
    List.concat_map
      (fun s ->
        match s with
        | PropAssign (Ident bname, prop, _) -> (
            if List.mem prop protected_fields then
              [
                gen_error
                  (Printf.sprintf
                     "Cannot assign to '%s.%s': '%s' is a read-only physics \
                      field"
                     bname prop prop);
              ]
            else if not (StringSet.mem bname body_set) then
              [
                gen_error
                  (Printf.sprintf "PropAssign: '%s' is not a declared body"
                     bname);
              ]
            else
              (* Warn if the property wasn't declared on the body *)
              let body = List.find_opt (fun b -> b.name = bname) prog.bodies in
              match body with
              | Some b when not (List.mem_assoc prop b.properties) ->
                  [
                    gen_warn
                      (Printf.sprintf
                         "Body '%s': assigning to undeclared property '%s'"
                         bname prop);
                  ]
              | _ -> [])
        | PropAssign (_, prop, _) ->
            if List.mem prop protected_fields then
              [
                gen_error
                  (Printf.sprintf
                     "Cannot assign to read-only physics field '%s'" prop);
              ]
            else []
        | If (_, t, e) -> (
            check_block t @ match e with Some b -> check_block b | None -> [])
        | ForEach (_, _, b) -> check_block b
        | OnCollision (_, _, b) -> check_block b
        | _ -> [])
      stmts
  in
  check_block prog.run.body

(* all checks *)
let analyse prog =
  let bodies_set = get_body_set prog in

  let env : (string, ty) Hashtbl.t = Hashtbl.create 32 in

  (* initialize globals *)
  List.iter
    (function
      | Assign (x, e) ->
          (* Use bodies_set here, not body_list *)
          let t = infer env bodies_set prog e in
          Hashtbl.replace env x t
      | _ -> ())
    prog.globals;

  let global_type_errors =
    List.concat_map
      (function
        | Assign (x, e) ->
            let undef = check_expr_in_env (get_global_scope prog) e "global" in

            if undef <> [] then undef
            else
              (* Use bodies_set here as well *)
              let t = infer env bodies_set prog e in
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
  (* ... rest of your checks ... *)
  let checks =
    [
      check_window;
      check_empty_program;
      (fun _ -> global_type_errors);
      check_body_scopes;
      (fun p -> check_force_lambdas env bodies_set p);
      (* Changed to bodies_set *)
      check_force_targets;
      check_duplicate_bodies;
      (fun p -> check_shape_dims env bodies_set p);
      check_body_field_access;
      (* Changed to bodies_set *)
      (fun p -> check_body_mass env bodies_set p);
      (fun p -> check_body_restitution env bodies_set p);
      (* Changed to bodies_set *)
      (fun p -> check_body_vectors env bodies_set p);
      (fun p -> check_body_properties_types env bodies_set p);
      (fun p -> check_body_tags_types env bodies_set p);
      (fun p -> check_property_access env bodies_set p);
      (* Changed to bodies_set *)
      check_run_params;
      check_run_block;
      check_all_div_zero;
      check_globals;
      check_global_reserved;
      check_prop_assigns;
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
