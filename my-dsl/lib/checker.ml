open Ast
module StringSet = Set.Make (String)

type ty = TNum | TTuple | TBody | TBool | TStr | TUndefined | TUnknown

let string_of_ty = function
  | TNum -> "number"
  | TTuple -> "vector"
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

type severity = Error | Warning

(* The part of the tree that a message is about. The checker works on the tree
   alone; Compile looks up where that part is written in the source. *)
type subject = Name of string | Expr of expr | Program
type diagnostic = { severity : severity; msg : string; about : subject }

let gen_error about str = { severity = Error; msg = str; about }
let gen_warn about str = { severity = Warning; msg = str; about }
let body_names prog = List.map (fun b -> b.name) prog.bodies
let get_body_set prog = StringSet.of_list (body_names prog)

(* -------------------------------------------------- *)
(* Symbol table                                       *)
(* -------------------------------------------------- *)

(* [env] gives the type of every name. The fields and properties of a body stand
   beside it: "ball" is a body, "ball.pos" a vector, "ball.energy" a number. No
   name in a program contains a dot, so they can't be confused with variables.
   [bodies] are the declared bodies that may be used at this point. *)

let lookup env bodies x =
  if StringSet.mem x bodies then TBody
  else match Hashtbl.find_opt env x with Some t -> t | None -> TUndefined

let is_known env bodies x = Hashtbl.mem env x || StringSet.mem x bodies
let member body name = body ^ "." ^ name

(* stands for "some body, I don't know which" in the symbol table *)
let any_body = "*"

let field_name = function
  | Mass -> "mass"
  | Pos -> "pos"
  | Vel -> "vel"
  | Radius -> "radius"
  | Width -> "width"
  | Height -> "height"
  | Force -> "force"
  | Acceleration -> "accel"

(* set of read-only bodyfields *)
let protected_fields =
  [ "pos"; "vel"; "mass"; "radius"; "width"; "height"; "force"; "accel" ]

(* ".radius" and ".x" are always read as built-in fields, so an own property
   with such a name could never be used. *)
let is_hidden name = List.mem name ("x" :: "y" :: protected_fields)

(* Only a circle has a radius, only a moving body has a force. *)
let fields_of b =
  [ ("pos", TTuple); ("vel", TTuple); ("mass", TNum) ]
  @ (match b.shape with
    | Circle _ -> [ ("radius", TNum) ]
    | Rectangle _ -> [ ("width", TNum); ("height", TNum) ])
  @
  match b.body_type with
  | Dynamic -> [ ("force", TTuple); ("accel", TTuple) ]
  | Static -> []

(* Let the variable [x] stand for any of the bodies [owners]: it has each field
   and property that at least one of them has. Where their types differ, the
   type is unknown. *)
let bind_body env x owners =
  let members =
    List.concat_map
      (fun b ->
        List.map fst (fields_of b) @ List.map fst b.properties
        |> List.filter_map (fun m ->
            Hashtbl.find_opt env (member b.name m)
            |> Option.map (fun t -> (m, t))))
      owners
  in
  let own = member x "" in
  Hashtbl.filter_map_inplace
    (fun key t -> if String.starts_with ~prefix:own key then None else Some t)
    env;
  Hashtbl.replace env x TBody;
  List.iter
    (fun (m, t) ->
      let t =
        match Hashtbl.find_opt env (member x m) with
        | None | Some TUndefined -> t
        | Some other -> if t = other || t = TUndefined then other else TUnknown
      in
      Hashtbl.replace env (member x m) t)
    members

(* the variable [x] gets a value of type [t] *)
let bind env prog x t =
  if t = TBody then bind_body env x prog.bodies else Hashtbl.replace env x t

(* -------------------------------------------------- *)
(* Types                                              *)
(* -------------------------------------------------- *)

(* The type of an expression. TUnknown means that the types do not fit together
   ([explain] says why). TUndefined means that something in it does not exist;
   [check_names] and [check_access] report that. *)
let rec infer env bodies expr =
  let member_type e name =
    match (infer env bodies e, e) with
    | TUndefined, _ -> TUndefined
    | TBody, Ident x -> lookup env StringSet.empty (member x name)
    | TBody, _ -> lookup env StringSet.empty (member any_body name)
    | _ -> TUnknown
  in
  match expr with
  | Float _ -> TNum
  | Bool _ -> TBool
  | Str _ -> TStr
  | Ident x -> lookup env bodies x
  | Magnitude e ->
      let t = infer env bodies e in
      if t = TUndefined then TUndefined
      else if t = TTuple then TNum
      else TUnknown
  | PolarToRec e | RecToPolar e ->
      let t = infer env bodies e in
      if t = TUndefined then TUndefined
      else if t = TTuple then TTuple
      else TUnknown
  | Tuple (e1, e2) ->
      let t1 = infer env bodies e1 in
      let t2 = infer env bodies e2 in
      if t1 = TUndefined || t2 = TUndefined then TUndefined
      else if t1 = TNum && t2 = TNum then TTuple
      else TUnknown
  | Unary (_, e) ->
      let t = infer env bodies e in
      if t = TUndefined then TUndefined
      else if t = TNum then TNum
      else if t = TTuple then TTuple
      else TUnknown
  | Binary (e1, op, e2) -> (
      let t1 = infer env bodies e1 in
      let t2 = infer env bodies e2 in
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
        | Eq | Ne -> if t1 = t2 && t1 <> TUnknown then TBool else TUnknown)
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
  | BodyField (e, field) -> member_type e (field_name field)
  | PropAccess (e, prop) -> member_type e prop
  | HasTag (e, tag) ->
      let t_body = infer env bodies e in
      let t_tag = infer env bodies tag in
      if t_body = TUndefined || t_tag = TUndefined then TUndefined
      else if t_body = TBody && t_tag <> TUnknown then TBool
      else TUnknown
  | Lambda _ -> TUnknown

(* A type error has been reported once; later uses need no second message. *)
let after_error t = if t = TUnknown then TUndefined else t

(* The symbol table for everything that is declared before the run block. Each
   value may only use what is declared before it, as in Python. *)
let declared_types prog =
  let env : (string, ty) Hashtbl.t = Hashtbl.create 32 in
  List.iter
    (function
      | Assign (x, e) ->
          Hashtbl.replace env x (after_error (infer env StringSet.empty e))
      | _ -> ())
    prog.globals;
  let declare before b =
    let own_properties =
      List.filter (fun (p, _) -> not (is_hidden p)) b.properties
      |> List.map (fun (p, e) -> (p, after_error (infer env before e)))
    in
    List.iter
      (fun (name, t) -> Hashtbl.replace env (member b.name name) t)
      (own_properties @ fields_of b);
    StringSet.add b.name before
  in
  ignore (List.fold_left declare StringSet.empty prog.bodies);
  bind_body env any_body prog.bodies;
  env

(* -------------------------------------------------- *)
(* Walking through expressions                        *)
(* -------------------------------------------------- *)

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

(* the direct parts of an expression *)
let children = function
  | Binary (l, _, r) | Logical (l, _, r) | Tuple (l, r) | HasTag (l, r) ->
      [ l; r ]
  | Unary (_, e)
  | Not e
  | BodyField (e, _)
  | Component (e, _)
  | Magnitude e
  | PropAccess (e, _)
  | PolarToRec e
  | RecToPolar e
  | Lambda (_, _, e) ->
      [ e ]
  | IfExpr (c, t, e) -> [ c; t; e ]
  | Float _ | Str _ | Ident _ | Bool _ -> []

let rec sub_exprs expr = expr :: List.concat_map sub_exprs (children expr)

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

(* the whole expressions of a program, without their parts *)
let all_program_exprs prog =
  let body_exprs b =
    Option.to_list b.mass @ Option.to_list b.vel
    @ (match b.shape with Circle r -> [ r ] | Rectangle (w, h) -> [ w; h ])
    @ (b.pos :: b.restitution :: b.tags)
    @ List.map snd b.properties
  in
  let force_exprs f = f.lambda :: Option.value f.target_tags ~default:[] in
  List.concat
    [
      List.concat_map body_exprs prog.bodies;
      List.concat_map force_exprs prog.forces;
      [ prog.run.steps; prog.run.dt ];
      List.concat_map stmt_exprs prog.globals;
      List.concat_map stmt_exprs prog.run.body;
    ]

(* A long sum is a deep tree too: ((1 + 2) + 3) + ... The parser limits the
   brackets, and this check limits the depth of the tree. *)
let check_depth prog =
  let rec deeper_than n e =
    n = 0 || List.exists (deeper_than (n - 1)) (children e)
  in
  all_program_exprs prog
  |> List.filter (deeper_than Parser.max_expr_depth)
  |> List.map (fun e ->
      gen_error (Expr e) "This expression is too long or nested too deeply.")

(* Evaluate a constant numeric expression, or return None. [known] gives the
   values of variables. *)
let eval_const_num ?(known = fun _ -> None) expr =
  let rec eval = function
    | Float f -> Some f
    | Ident x -> known x
    | Unary (Neg, e) -> Option.map (fun v -> -.v) (eval e)
    | Unary (Posv, e) -> eval e
    | Binary (l, op, r) -> (
        match (eval l, op, eval r) with
        | Some l, Add, Some r -> Some (l +. r)
        | Some l, Sub, Some r -> Some (l -. r)
        | Some l, Mul, Some r -> Some (l *. r)
        | Some l, Div, Some r when r <> 0.0 -> Some (l /. r)
        | Some l, Pow, Some r -> Some (l ** r)
        | _ -> None)
    | _ -> None
  in
  eval expr

(* The values of the global variables before the first step, if they can be
   computed here: with "m = 0.0", a body can't have "mass = m". *)
let start_values prog =
  List.fold_left
    (fun known stmt ->
      match stmt with
      | Assign (x, e) ->
          let value = eval_const_num ~known e in
          fun y -> if y = x then value else known y
      | _ -> known)
    (fun _ -> None)
    prog.globals

(* -------------------------------------------------- *)
(* Checks for one expression                          *)
(* -------------------------------------------------- *)

(* names that are not declared, or not yet *)
let check_names env bodies context expr =
  let error id =
    let reason =
      match id with
      | "time" | "dt" -> "can only be used in a force or after the run block"
      | "steps" -> "can only be used inside 'run { ... }'"
      | _ -> "is used before it was declared"
    in
    let variables =
      List.of_seq (Hashtbl.to_seq_keys env)
      |> List.filter (fun x -> not (String.contains x '.'))
    in
    let known = StringSet.elements bodies @ variables in
    let hint = Suggest.hint id known in
    gen_error (Name id) (Printf.sprintf "%s: '%s' %s.%s" context id reason hint)
  in
  let unknown =
    List.filter (fun id -> not (is_known env bodies id)) (free_idents [] expr)
  in
  (* one message for each name, at the first place where it is used *)
  List.sort_uniq compare unknown
  |> List.map (fun id -> error (List.find (( = ) id) unknown))

(* fields and properties that the body does not have *)
let check_access env bodies prog expr =
  let missing e name =
    infer env bodies e = TBody
    &&
    let owner = match e with Ident x -> x | _ -> any_body in
    not (Hashtbl.mem env (member owner name))
  in
  let error part =
    match part with
    | BodyField (e, field) when missing e (field_name field) ->
        let who =
          match e with
          | Ident x when StringSet.mem x bodies -> Printf.sprintf "Body '%s'" x
          | _ -> "All bodies here"
        in
        let reason =
          match field with
          | Radius -> "radius not allowed for rectangle"
          | Width | Height -> "width/height not allowed for circle"
          | _ -> "force/acceleration only allowed for dynamic bodies"
        in
        Some (gen_error (Expr part) (Printf.sprintf "%s: %s." who reason))
    | PropAccess (e, prop) when missing e prop ->
        let who, owners =
          match e with
          | Ident x when StringSet.mem x bodies ->
              ( Printf.sprintf "Body '%s' has no" x,
                List.filter (fun b -> b.name = x) prog.bodies )
          | _ -> ("No body here has a", prog.bodies)
        in
        let known =
          List.concat_map
            (fun b -> List.map fst b.properties @ List.map fst (fields_of b))
            owners
        in
        Some
          (gen_error (Name prop)
             (Printf.sprintf "%s property '%s'.%s" who prop
                (Suggest.hint prop known)))
    | _ -> None
  in
  List.filter_map error (sub_exprs expr)

(* div-zero check *)
let check_div_zero_in_expr expr =
  List.filter_map
    (function
      | Binary (_, Div, r) when eval_const_num r = Some 0.0 ->
          Some (gen_error (Expr r) "Division by zero is not allowed.")
      | _ -> None)
    (sub_exprs expr)

(* Why [infer] found no type: the smallest part whose own parts all have one,
   and what is wrong with it *)
let rec explain env bodies expr =
  let ty e = infer env bodies e in
  let name e = string_of_ty (ty e) in
  match List.find_opt (fun e -> ty e = TUnknown) (children expr) with
  | Some part when match expr with Lambda _ -> false | _ -> true ->
      explain env bodies part
  | _ ->
      let needs what wanted e =
        Printf.sprintf "%s needs a %s, but got %s" what wanted (name e)
      in
      let reason =
        match expr with
        | Binary (l, op, r) ->
            let sign, wanted =
              match op with
              | Add -> ("+", "two numbers or two vectors")
              | Sub -> ("-", "two numbers or two vectors")
              | Mul -> ("*", "two numbers, or a number and a vector")
              | Div -> ("/", "a number or vector, and a number")
              | Pow -> ("^", "two numbers")
              | Gt -> (">", "two numbers")
              | Lt -> ("<", "two numbers")
              | Ge -> (">=", "two numbers")
              | Le -> ("<=", "two numbers")
              | Eq -> ("==", "two values of the same type")
              | Ne -> ("!=", "two values of the same type")
            in
            Printf.sprintf "'%s' needs %s, but got %s and %s" sign wanted
              (name l) (name r)
        | Logical (l, op, r) ->
            Printf.sprintf "'%s' needs two booleans, but got %s and %s"
              (match op with And -> "and" | Or -> "or")
              (name l) (name r)
        | Not e -> needs "'not'" "boolean" e
        | Unary (_, e) -> needs "a sign" "number or a vector" e
        | Tuple (x, y) ->
            Printf.sprintf "a vector needs two numbers, but got %s and %s"
              (name x) (name y)
        | IfExpr (c, _, _) when ty c <> TBool ->
            needs "the condition of 'if'" "boolean" c
        | IfExpr (_, t, e) ->
            Printf.sprintf
              "both branches of 'if' need the same type, but got %s and %s"
              (name t) (name e)
        | Component (e, _) -> needs "'.x' or '.y'" "vector" e
        | Magnitude e -> needs "'mag'" "vector" e
        | PolarToRec e -> needs "'polar_to_rec'" "vector" e
        | RecToPolar e -> needs "'rec_to_polar'" "vector" e
        | HasTag (e, _) -> needs "'.hastag'" "body" e
        | BodyField (e, _) when ty e <> TBody -> needs "a field" "body" e
        | PropAccess (e, _) when ty e <> TBody -> needs "a property" "body" e
        | PropAccess (_, prop) ->
            Printf.sprintf "'%s' has different types in different bodies" prop
        | Lambda _ -> "a function (b) { ... } can only stand in a force"
        | _ -> "this has no type"
      in
      (expr, reason)

(* All mistakes inside [expr], and its type. The type is TUndefined if there is
   a mistake, so that nothing is reported twice. [what] names the use. *)
let check_expr env bodies prog context what expr =
  let errs =
    check_names env bodies context expr
    @ check_access env bodies prog expr
    @ check_div_zero_in_expr expr
  in
  if errs <> [] then (errs, TUndefined)
  else
    match infer env bodies expr with
    | TUnknown ->
        let part, reason = explain env bodies expr in
        let msg = Printf.sprintf "%s: %s: %s." context what reason in
        ([ gen_error (Expr part) msg ], TUndefined)
    | t -> ([], t)

(* The same, and [expr] must have the type [wanted]; [rule] says so. *)
let check_type env bodies prog context wanted rule expr =
  let errs, t = check_expr env bodies prog context "type error" expr in
  if t = wanted || t = TUndefined then errs
  else
    let msg =
      Printf.sprintf "%s: %s, but got %s." context rule (string_of_ty t)
    in
    [ gen_error (Expr expr) msg ]

(* -------------------------------------------------- *)
(* Declarations                                       *)
(* -------------------------------------------------- *)

(* globals, in their order: each one may use the ones before it, but no body *)
let check_globals prog =
  let env = Hashtbl.create 32 in
  List.concat_map
    (function
      | Assign (x, e) ->
          let context = Printf.sprintf "Global '%s'" x in
          let errs, t =
            check_expr env StringSet.empty prog context "type mismatch" e
          in
          Hashtbl.replace env x t;
          errs
      | _ -> [])
    prog.globals

(* duplicate body names *)
let check_duplicate_bodies prog =
  let seen = Hashtbl.create (List.length prog.bodies) in
  List.iter
    (function Assign (x, _) -> Hashtbl.replace seen x "variable" | _ -> ())
    prog.globals;
  List.filter_map
    (fun b ->
      let error msg = Some (gen_error (Name b.name) msg) in
      if List.mem b.name reserved_keywords then
        error
          (Printf.sprintf "Invalid body name '%s': reserved keyword." b.name)
      else
        match Hashtbl.find_opt seen b.name with
        | Some "body" ->
            error
              (Printf.sprintf
                 "Duplicate body declaration: '%s' is defined more than once."
                 b.name)
        | Some _ ->
            error
              (Printf.sprintf "'%s' is already the name of a variable." b.name)
        | None ->
            Hashtbl.add seen b.name "body";
            None)
    prog.bodies

(* force targets reference to defined bodies *)
let check_force_targets prog =
  let known = body_names prog in
  concat_mapi
    (fun i f ->
      List.filter_map
        (fun t ->
          match List.find_opt (fun b -> b.name = t) prog.bodies with
          | Some { body_type = Dynamic; _ } -> None
          | Some _ ->
              Some
                (gen_warn (Name t)
                   (Printf.sprintf
                      "Force #%d: target '%s' has no mass, so it never moves."
                      (i + 1) t))
          | None ->
              Some
                (gen_error (Name t)
                   (Printf.sprintf
                      "Force #%d: target '%s' is not a declared body.%s" (i + 1)
                      t (Suggest.hint t known))))
        (Option.value f.targets ~default:[]))
    prog.forces

(* A tag is usually a plain string. Any other expression has a value only when
   the program runs, so it may be equal to every tag. *)
let may_be_equal tag1 tag2 =
  match (tag1, tag2) with Str a, Str b -> a = b | _ -> true

(* the tags of a force: their types, and whether any body has them *)
let check_force_tags env bodies prog =
  let all_tags = List.concat_map (fun b -> b.tags) prog.bodies in
  let known =
    List.filter_map (function Str s -> Some s | _ -> None) all_tags
  in
  concat_mapi
    (fun i f ->
      let context = Printf.sprintf "Force #%d" (i + 1) in
      List.concat_map
        (fun tag ->
          fst
            (check_expr env bodies prog context "invalid expression in tag" tag)
          @
          match tag with
          | Str s when not (List.exists (may_be_equal tag) all_tags) ->
              [
                gen_warn (Expr tag)
                  (Printf.sprintf "%s: no body has the tag \"%s\".%s" context s
                     (Suggest.hint s known));
              ]
          | _ -> [])
        (Option.value f.target_tags ~default:[]))
    prog.forces

(* The bodies that a force can act on: those it names, those with one of its
   tags, or all if it has neither list. Static bodies never move. *)
let force_bodies prog f =
  let wanted b =
    match (f.targets, f.target_tags) with
    | None, None -> true
    | targets, tags ->
        List.mem b.name (Option.value targets ~default:[])
        || List.exists
             (fun tag -> List.exists (may_be_equal tag) b.tags)
             (Option.value tags ~default:[])
  in
  List.filter (fun b -> b.body_type = Dynamic && wanted b) prog.bodies

(* The symbol table inside a force: its parameter hides everything else of that
   name and stands for the bodies that the force acts on. *)
let force_scope env bodies prog f param =
  let local_env = Hashtbl.copy env in
  let owners = match force_bodies prog f with [] -> prog.bodies | l -> l in
  bind_body local_env param owners;
  Hashtbl.replace local_env "time" TNum;
  Hashtbl.replace local_env "dt" TNum;
  (local_env, StringSet.remove param bodies)

(* check force lambda *)
let check_force_lambdas env bodies prog =
  concat_mapi
    (fun i f ->
      let context = Printf.sprintf "Force #%d" (i + 1) in
      match f.lambda with
      | Lambda (param, _, body_expr) ->
          let param_errs =
            if List.mem param reserved_keywords then
              [
                gen_error (Name param)
                  (Printf.sprintf
                     "%s: invalid parameter name '%s' (reserved keyword)."
                     context param);
              ]
            else []
          in
          let local_env, local_bodies = force_scope env bodies prog f param in
          param_errs
          @ check_type local_env local_bodies prog context TTuple
              "must return (num, num)" body_expr
      | e ->
          [
            gen_error (Expr e)
              (context ^ ": expected lambda, for example (b) { (0.0, -9.8) }.");
          ])
    prog.forces

(* window check *)
let check_window prog =
  let check name e =
    match e with
    | Float v when v >= 1.0 && v <= 16384.0 -> []
    | Float v ->
        [
          gen_error (Expr e)
            (Printf.sprintf
               "window: %s must be from 1 to 16384 pixels (got %g)." name v);
        ]
    | _ ->
        [
          gen_error (Expr e)
            (Printf.sprintf "window: %s must be a float value." name);
        ]
  in
  check "width" prog.window.width @ check "height" prog.window.height

(* the fields of each body; they may use globals and the bodies before it *)
let check_bodies env prog =
  let value = eval_const_num ~known:(start_values prog) in
  let check_body before b =
    let context = Printf.sprintf "Body '%s'" b.name in
    let expect = check_type env before prog context in
    let positive name e =
      let errs = expect TNum (name ^ " must be numeric") e in
      match value e with
      | Some v when errs = [] && not (v > 0.0) ->
          let msg = Printf.sprintf "%s: %s must be positive." context name in
          [ gen_error (Expr e) msg ]
      | _ -> errs
    in
    let shape_errs =
      match b.shape with
      | Circle r -> positive "radius" r
      | Rectangle (w, h) -> positive "width" w @ positive "height" h
    in
    let mass_errs =
      match (b.body_type, b.mass) with
      | Dynamic, None ->
          [ gen_warn (Name b.name) (context ^ ": dynamic body has no mass.") ]
      | Dynamic, Some e -> positive "mass" e
      | Static, Some e ->
          [ gen_warn (Expr e) (context ^ ": static body mass is ignored.") ]
      | Static, None -> []
    in
    let restitution_errs =
      let errs = expect TNum "restitution must be numeric" b.restitution in
      match value b.restitution with
      | Some r when errs = [] && not (r >= 0.0 && r <= 1.0) ->
          [
            gen_error (Expr b.restitution)
              (context ^ ": restitution must be between 0 and 1.");
          ]
      | _ -> errs
    in
    let pos_errs = expect TTuple "pos must be a vector" b.pos in
    let vel_errs =
      match b.vel with
      | Some v -> expect TTuple "vel must be a vector" v
      | None -> []
    in
    let any_type what e = fst (check_expr env before prog context what e) in
    let property_errs =
      List.concat_map
        (fun (name, e) ->
          let hidden =
            if is_hidden name then
              [
                gen_warn (Name name)
                  (Printf.sprintf
                     "%s: the property '%s' can't be read, because '.%s' is a \
                      built-in field."
                     context name name);
              ]
            else []
          in
          hidden
          @ any_type
              (Printf.sprintf "invalid expression in property '%s'" name)
              e)
        b.properties
    in
    let tag_errs =
      List.concat_map (any_type "invalid expression in tag") b.tags
    in
    mass_errs @ pos_errs @ vel_errs @ shape_errs @ restitution_errs
    @ property_errs @ tag_errs
  in
  let rec loop before = function
    | [] -> []
    | b :: rest -> check_body before b @ loop (StringSet.add b.name before) rest
  in
  loop StringSet.empty prog.bodies

(* run param checks *)
let check_run_params prog =
  let check name e ok rule =
    match eval_const_num e with
    | Some v when Float.is_finite v && ok v -> []
    | Some v ->
        [
          gen_error (Expr e)
            (Printf.sprintf "run: '%s' must be %s (got %g)." name rule v);
        ]
    | None ->
        [
          gen_error (Expr e)
            (Printf.sprintf
               "run: '%s' must be a number, without variables in it." name);
        ]
  in
  check "steps" prog.run.steps (fun s -> s >= 1.0) "at least 1"
  @ check "dt" prog.run.dt (fun d -> d > 0.0) "positive"

let check_empty_program prog =
  if prog.bodies = [] then
    [ gen_warn Program "Program declares no bodies, so nothing will move." ]
  else []

let check_global_reserved prog =
  List.filter_map
    (function
      | Assign (name, _) when List.mem name reserved_keywords ->
          Some
            (gen_error (Name name)
               (Printf.sprintf "Invalid global variable '%s': reserved keyword."
                  name))
      | _ -> None)
    prog.globals

(* -------------------------------------------------- *)
(* Run block                                          *)
(* -------------------------------------------------- *)

let check_run_block env bodies prog =
  let error about msg = gen_error about ("run block: " ^ msg) in
  let expr env what e = check_expr env bodies prog "run block" what e in
  let expect env wanted rule e =
    check_type env bodies prog "run block" wanted rule e
  in

  let check_reserved name =
    if List.mem name reserved_keywords then
      [
        error (Name name)
          (Printf.sprintf "invalid variable name '%s' (reserved keyword)." name);
      ]
    else []
  in

  (* Only the properties of a declared body can be changed. [t] is the type of
     the new value. *)
  let check_prop_target env target prop t =
    match target with
    | Ident x when StringSet.mem x bodies -> (
        let owner = List.find (fun b -> b.name = x) prog.bodies in
        let property = member x prop in
        if List.mem prop protected_fields then
          [
            gen_error (Name prop)
              (Printf.sprintf
                 "Cannot assign to '%s': '%s' is a read-only physics field."
                 property prop);
          ]
        else if not (List.mem_assoc prop owner.properties) then
          [
            gen_warn (Name prop)
              (Printf.sprintf
                 "Body '%s': assigning to undeclared property '%s'.%s" x prop
                 (Suggest.hint prop (List.map fst owner.properties)));
          ]
        else
          match Hashtbl.find_opt env property with
          | Some old when old <> t && old <> TUndefined && t <> TUndefined ->
              [
                error (Name prop)
                  (Printf.sprintf "'%s' is a %s and can't become a %s." property
                     (string_of_ty old) (string_of_ty t));
              ]
          | _ -> [])
    | Ident x when Hashtbl.mem env x ->
        [
          error (Expr target)
            (Printf.sprintf
               "'%s' is not a declared body. Only the properties of declared \
                bodies can get new values."
               x);
        ]
    | e -> check_names env bodies "run block" e
  in

  (* [outer] holds what was declared outside the block, [env] also the variables
     of the block itself; they end with the block. *)
  let rec check_block outer stmts =
    let env = Hashtbl.copy outer in
    List.concat_map (check_stmt outer env) stmts
  and check_stmt outer env = function
    | Assign (name, e) -> (
        let errs, t =
          expr env ("type error in assignment to '" ^ name ^ "'") e
        in
        if StringSet.mem name bodies then
          error (Name name)
            (Printf.sprintf "'%s' is a body and can't get a new value." name)
          :: errs
        else
          match Hashtbl.find_opt outer name with
          (* The block may run or not, and the whole run block is repeated in
             each step. So a variable from outside must keep its type. *)
          | Some old when old <> t && old <> TUndefined && t <> TUndefined ->
              [
                error (Name name)
                  (Printf.sprintf "'%s' is a %s and can't become a %s." name
                     (string_of_ty old) (string_of_ty t));
              ]
          | _ ->
              bind env prog name t;
              check_reserved name @ errs)
    | If (cond, block, else_blk) ->
        let cond_errs = expect env TBool "if condition must be boolean" cond in
        let type_warn =
          match cond with
          | Float _ ->
              [
                gen_warn (Expr cond)
                  "run block: if-condition is a float literal.";
              ]
          | _ -> []
        in
        cond_errs @ type_warn @ check_block env block
        @ check_block env (Option.value else_blk ~default:[])
    | Print es ->
        List.concat_map
          (fun e -> fst (expr env "type error in print expression" e))
          es
    | Impulse (target_expr, vec_expr) ->
        expect env TBody "impulse target must be a body" target_expr
        @ expect env TTuple "impulse vector must be a tuple (num, num)" vec_expr
    | ForEach (v, cond_opt, blk) ->
        let name_errs =
          if is_known env bodies v then
            (* in Python the loop would overwrite the other meaning *)
            [
              error (Name v)
                (Printf.sprintf
                   "the name '%s' is already in use. Choose another one for \
                    the loop."
                   v);
            ]
          else check_reserved v
        in
        (* v is bound as TBody inside the block *)
        let inner_env = Hashtbl.copy env in
        bind inner_env prog v TBody;
        let cond_errs =
          match cond_opt with
          | None -> []
          | Some cond ->
              expect inner_env TBool "foreach condition must be boolean" cond
        in
        name_errs @ cond_errs @ check_block inner_env blk
    | OnCollision (v1, v2, blk) ->
        (* v1, v2 must be of type body (either declared body or variable) *)
        let check_body_var v =
          match lookup env bodies v with
          | TBody -> []
          | TUndefined ->
              if Hashtbl.mem env v then []
              else check_names env bodies "oncollision" (Ident v)
          | t ->
              [
                gen_error (Name v)
                  (Printf.sprintf "oncollision: '%s' is not a body, but a %s." v
                     (string_of_ty t));
              ]
        in
        check_body_var v1 @ check_body_var v2 @ check_block env blk
    | PropAssign (body_expr, prop, rhs) ->
        let errs, t =
          expr env (Printf.sprintf "type error in assignment to '%s'" prop) rhs
        in
        check_prop_target env body_expr prop t @ errs
  in
  Hashtbl.replace env "time" TNum;
  Hashtbl.replace env "dt" TNum;
  check_block env prog.run.body

(* all checks *)
let analyse prog =
  let bodies_set = get_body_set prog in
  let env = declared_types prog in
  let checks =
    [
      check_window;
      check_empty_program;
      check_globals;
      check_global_reserved;
      check_duplicate_bodies;
      check_bodies env;
      check_force_targets;
      check_force_tags env bodies_set;
      check_force_lambdas env bodies_set;
      check_run_params;
      check_run_block (Hashtbl.copy env) bodies_set;
    ]
  in
  let all =
    match check_depth prog with
    | [] -> List.concat_map (fun f -> f prog) checks
    | too_deep -> too_deep
  in
  List.partition (fun d -> d.severity = Error) all
