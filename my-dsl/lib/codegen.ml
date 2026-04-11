(* -------------------------------------------------- *)
(* codegen.ml                                         *)
(* Translates PhySim AST into Python + Pygame code    *)
(* -------------------------------------------------- *)

open Ast

(* -------------------------------------------------- *)
(* Buffer                                             *)
(* -------------------------------------------------- *)

let buf = Buffer.create 2048
let emit line = Buffer.add_string buf (line ^ "\n")
let emit_blank () = Buffer.add_string buf "\n"
let get_code () = Buffer.contents buf

let write_output code =
  let path = Filename.concat (Sys.getcwd ()) "generated/output.py" in
  let oc = open_out path in
  output_string oc code;
  close_out oc

(* -------------------------------------------------- *)
(* emit_expr                                          *)
(* -------------------------------------------------- *)

let rec emit_expr (tenv : (string, Checker.ty) Hashtbl.t) (e : expr) : string =
  let rec is_tuple_expr = function
    | Tuple _ | BodyField (_, (Pos | Vel | Acceleration | Force)) -> true
    | Ident n ->
      (match Hashtbl.find_opt tenv n with
        | Some Checker.TTuple -> true
        | _ -> false)
    | Binary (a, (Add | Sub), b) -> is_tuple_expr a || is_tuple_expr b
    | Binary (a, Mul, b) -> is_tuple_expr a || is_tuple_expr b
    | Binary (a, Div, _) -> is_tuple_expr a
    | Unary (_, a) -> is_tuple_expr a
    | _ -> false
  in
  match e with
  | Float f -> Printf.sprintf "%g" f
  | Str s -> Printf.sprintf "\"%s\"" s
  | Bool true -> "True"
  | Bool false -> "False"
  | Ident "time" -> "time"
  | Ident "dt"   -> "dt"
  | Ident name -> name
  (* ---------- UNARY ---------- *)
  | Unary (Neg, e) ->
      let s = emit_expr tenv e in
      if Hashtbl.find_opt tenv "__tuple_check" = None && is_tuple_expr e then
        Printf.sprintf "[-(x) for x in (%s)]" s
      else Printf.sprintf "(-(%s))" s
  | Unary (Posv, e) ->
      let s = emit_expr tenv e in
      if is_tuple_expr e then Printf.sprintf "[(x) for x in (%s)]" s
      else Printf.sprintf "(%s)" s
  | Not e -> Printf.sprintf "(not (%s))" (emit_expr tenv e)
  (* ---------- FUNCTIONS ---------- *)
  | Magnitude e -> Printf.sprintf "(length(%s))" (emit_expr tenv e)
| PolarToRec e ->
    let s = emit_expr tenv e in
    Printf.sprintf "[(%s)[0] * math.cos((%s)[1]), (%s)[0] * math.sin((%s)[1])]"
      s s s s
| RecToPolar e ->
    let s = emit_expr tenv e in
    Printf.sprintf "[(length([(%s)[0], (%s)[1]])), math.atan2((%s)[1], (%s)[0])]"
      s s s s

  (* ---------- TUPLE DETECTION ---------- *)
  | Binary (l, Mul, r) ->
      if is_tuple_expr r then
        Printf.sprintf "[_sv * (%s) for _sv in (%s)]" (emit_expr tenv l)
          (emit_expr tenv r)
      else if is_tuple_expr l then
        Printf.sprintf "[_sv * (%s) for _sv in (%s)]" (emit_expr tenv r)
          (emit_expr tenv l)
      else Printf.sprintf "((%s) * (%s))" (emit_expr tenv l) (emit_expr tenv r)
  | Binary (l, ((Add | Sub) as op), r) ->
      let op_s = match op with Add -> "+" | Sub -> "-" | _ -> assert false in
      if is_tuple_expr l && is_tuple_expr r then
        Printf.sprintf "[_a %s _b for _a, _b in zip((%s), (%s))]" op_s
          (emit_expr tenv l) (emit_expr tenv r)
      else
        Printf.sprintf "((%s) %s (%s))" (emit_expr tenv l) op_s
          (emit_expr tenv r)
  | Binary (l, Div, r) ->
      if is_tuple_expr l then
        Printf.sprintf "[_sv / (%s) for _sv in (%s)]" (emit_expr tenv r)
          (emit_expr tenv l)
      else Printf.sprintf "((%s) / (%s))" (emit_expr tenv l) (emit_expr tenv r)
  (* ---------- OTHER BINOPS ---------- *)
  | Binary (l, op, r) ->
      let s =
        match op with
        | Add -> "+"
        | Sub -> "-"
        | Mul -> "*"
        | Div -> "/"
        | Gt -> ">"
        | Lt -> "<"
        | Ge -> ">="
        | Le -> "<="
        | Eq -> "=="
        | Ne -> "!="
        | Pow -> "**"
      in
      Printf.sprintf "((%s) %s (%s))" (emit_expr tenv l) s (emit_expr tenv r)
  (* ---------- LOGICAL ---------- *)
  | Logical (l, And, r) ->
      Printf.sprintf "((%s) and (%s))" (emit_expr tenv l) (emit_expr tenv r)
  | Logical (l, Or, r) ->
      Printf.sprintf "((%s) or (%s))" (emit_expr tenv l) (emit_expr tenv r)
  (* ---------- TUPLE ---------- *)
  | Tuple (x, y) ->
      Printf.sprintf "[(%s), (%s)]" (emit_expr tenv x) (emit_expr tenv y)
  (* ---------- BODY FIELD ---------- *)
  | BodyField (e, f) ->
      let f_s =
        match f with
        | Mass -> "mass"
        | Pos -> "pos"
        | Vel -> "vel"
        | Radius -> "radius"
        | Width -> "width"
        | Height -> "height"
        | Force -> "force"
        | Acceleration -> "accel"
      in
      Printf.sprintf "((%s)[\"%s\"])" (emit_expr tenv e) f_s
  (* ---------- COMPONENT ---------- *)
  | Component (e, X) -> Printf.sprintf "((%s)[0])" (emit_expr tenv e)
  | Component (e, Y) -> Printf.sprintf "((%s)[1])" (emit_expr tenv e)
  (* ---------- IF EXPRESSION ---------- *)
  | IfExpr (cond, then_e, else_e) ->
      Printf.sprintf "((%s) if (%s) else (%s))" (emit_expr tenv then_e)
        (emit_expr tenv cond) (emit_expr tenv else_e)
  | Lambda _ -> failwith "codegen: Lambda should not appear in emit_expr"
  | HasTag (obj_expr, tag_expr) ->
      let obj_code = emit_expr tenv obj_expr in
      let tag_code = emit_expr tenv tag_expr in
      Printf.sprintf "((%s) in (%s)['tags'])" tag_code obj_code
  | PropAccess (e, prop) ->
    Printf.sprintf "((%s)[\"properties\"][\"%s\"])" (emit_expr tenv e) prop

(* -------------------------------------------------- *)
(* emit_header                                        *)
(* -------------------------------------------------- *)

let emit_header tenv (w : window) =
  emit "import pygame";
  emit "import math";
  emit "import sys";
  emit_blank ();
  emit "pygame.init()";
  emit
    (Printf.sprintf "WIDTH, HEIGHT = %s, %s" (emit_expr tenv w.width)
       (emit_expr tenv w.height));
  emit "screen = pygame.display.set_mode((WIDTH, HEIGHT))";
  emit "pygame.display.set_caption(\"PhySim Simulation\")";
  emit "clock  = pygame.time.Clock()";
  emit_blank ();
  emit "BG_COLOUR      = (40,  40,  45)";
  emit "DYNAMIC_COLOUR = (100, 180, 255)";
  emit "STATIC_COLOUR  = (200, 200, 200)";
  emit_blank ();
  emit "# ---- collision helpers ----";
  emit "def dot(a, b): return a[0]*b[0] + a[1]*b[1]";
  emit "def sub(a, b): return [a[0]-b[0], a[1]-b[1]]";
  emit "def length(v): return (v[0]**2 + v[1]**2) ** 0.5";
  emit "def normalize(v):";
  emit "    l = length(v)";
  emit "    return [0,0] if l == 0 else [v[0]/l, v[1]/l]";
  emit "def _fmt(v):";
  emit "    if isinstance(v, float) or isinstance(v, int):";
  emit "        return f'{float(v):.3f}'";
  emit "    if isinstance(v, list) and len(v) == 2:";
  emit "        return f'[{float(v[0]):.3f}, {float(v[1]):.3f}]'";
  emit "    return v";
  emit_blank ()

(* -------------------------------------------------- *)
(* emit_stmt and emit_globals                         *)
(* -------------------------------------------------- *)

let rec emit_stmt tenv (indent : string) (s : stmt) =
  match s with
  | Assign (name, e) ->
    let rec is_tuple_expr = function
      | Tuple _ | BodyField (_, (Pos | Vel | Acceleration | Force)) -> true
      | Ident n ->
        (match Hashtbl.find_opt tenv n with
          | Some Checker.TTuple -> true
          | _ -> false)
      | Binary (a, (Add | Sub), b) -> is_tuple_expr a && is_tuple_expr b
      | Binary (a, Mul, b) -> is_tuple_expr a || is_tuple_expr b
      | Binary (a, Div, _) -> is_tuple_expr a
      | Unary (_, a) -> is_tuple_expr a
      | _ -> false
    in
    if is_tuple_expr e then Hashtbl.replace tenv name Checker.TTuple;
    emit (Printf.sprintf "%s%s = %s" indent name (emit_expr tenv e))
  | PropAssign (body_expr, prop, rhs) ->
      let b = emit_expr tenv body_expr in
      let v = emit_expr tenv rhs in
      let rec is_tuple_expr = function
        | Tuple _ | BodyField (_, (Pos | Vel | Acceleration | Force)) -> true
        | Ident n -> (match Hashtbl.find_opt tenv n with
            | Some Checker.TTuple -> true | _ -> false)
        | Binary (a, (Add | Sub), b) -> is_tuple_expr a && is_tuple_expr b
        | Binary (a, Mul, b) -> is_tuple_expr a || is_tuple_expr b
        | Binary (a, Div, _) -> is_tuple_expr a
        | Unary (_, a) -> is_tuple_expr a
        | _ -> false
      in
      ignore is_tuple_expr;
      emit (Printf.sprintf "%s%s[\"%s\"] = %s" indent b prop v)
  | If (cond, blk, else_blk) -> (
      emit (Printf.sprintf "%sif %s:" indent (emit_expr tenv cond));
      if blk = [] then emit (Printf.sprintf "%s    pass" indent)
      else List.iter (emit_stmt tenv (indent ^ "    ")) blk;
      match else_blk with
      | Some eb ->
          emit (Printf.sprintf "%selse:" indent);
          List.iter (emit_stmt tenv (indent ^ "    ")) eb
      | None -> ())
  | Print es ->
      let format_arg e = Printf.sprintf "_fmt(%s)" (emit_expr tenv e) in
      let args = String.concat ", " (List.map format_arg es) in
      emit (Printf.sprintf "%sprint(%s)" indent args)
  | ForEach (v, cond_opt, b) -> (
      emit (Printf.sprintf "%sfor %s in _bodies:" indent v);
      match cond_opt with
      | None ->
          if b = [] then emit (Printf.sprintf "%s    pass" indent)
          else List.iter (emit_stmt tenv (indent ^ "    ")) b
      | Some cond ->
          emit (Printf.sprintf "%s    if %s:" indent (emit_expr tenv cond));
          if b = [] then emit (Printf.sprintf "%s        pass" indent)
          else List.iter (emit_stmt tenv (indent ^ "        ")) b)
  | Impulse (target_expr, vec_expr) ->
      (* target_expr is an Ident of a body name *)
      let bname = emit_expr tenv target_expr in
      let vec = emit_expr tenv vec_expr in
      emit (Printf.sprintf "%sif %s[\"type\"] == \"dynamic\":" indent bname);
      emit (Printf.sprintf "%s    _imp = %s" indent vec);
      emit
        (Printf.sprintf "%s    %s[\"vel\"][0] += _imp[0] / %s[\"mass\"]" indent
           bname bname);
      emit
        (Printf.sprintf "%s    %s[\"vel\"][1] += _imp[1] / %s[\"mass\"]" indent
           bname bname)
  | OnCollision _ ->
      (* OnCollision is fully handled in emit_simulation's collision-dispatch 
         loop and must never fall through to emit_stmt. Raise so the bug is 
         visible rather than silently wrong. *)
      failwith
        "codegen: OnCollision reached emit_stmt — must be handled in \
         emit_simulation only"

let emit_globals tenv (globals : stmt list) =
  if globals <> [] then begin
    emit "# ---- globals ----";
    List.iter (emit_stmt tenv "") globals;
    emit_blank ()
  end

(* -------------------------------------------------- *)
(* emit_body                                          *)
(* -------------------------------------------------- *)

let emit_body tenv (b : body) =
  let mass_str =
    match b.mass with Some m -> emit_expr tenv m | None -> "0.0"
  in
  let pos_str = emit_expr tenv b.pos in
  let vel_str =
    match b.vel with Some v -> emit_expr tenv v | None -> "[0.0, 0.0]"
  in
  let type_str =
    match b.body_type with Dynamic -> "\"dynamic\"" | Static -> "\"static\""
  in
  let shape_lines =
    match b.shape with
    | Circle r ->
        [
          "\"shape\" : \"circle\",";
          Printf.sprintf "\"radius\" : %s," (emit_expr tenv r);
        ]
    | Rectangle (w, h) ->
        [
          "\"shape\" : \"rectangle\",";
          Printf.sprintf "\"width\" : %s," (emit_expr tenv w);
          Printf.sprintf "\"height\" : %s," (emit_expr tenv h);
        ]
  in
  let label =
    match b.body_type with Dynamic -> "dynamic" | Static -> "static"
  in
  emit (Printf.sprintf "# %s (%s)" b.name label);
  emit (Printf.sprintf "%s = {" b.name);
  emit (Printf.sprintf "    \"mass\"   : %s," mass_str);
  emit (Printf.sprintf "    \"pos\"    : %s," pos_str);
  emit (Printf.sprintf "    \"vel\"    : %s," vel_str);
  emit (Printf.sprintf "    \"type\"   : %s," type_str);
  emit "    \"force\"  : [0.0, 0.0],";
  emit "    \"accel\"  : [0.0, 0.0],";
  emit
    (Printf.sprintf "    \"restitution\" : %s," (emit_expr tenv b.restitution));

  (* --- NEW: CUSTOM PROPERTIES --- *)
  emit "    \"properties\" : {";
  List.iter
    (fun (name, expr) ->
      emit (Printf.sprintf "        \"%s\" : %s," name (emit_expr tenv expr)))
    b.properties;
  emit "    },";

  (* --- NEW: TAGS --- *)
  let tags_code =
    "[" ^ String.concat ", " (List.map (emit_expr tenv) b.tags) ^ "]"
  in
  emit (Printf.sprintf "    \"tags\": %s," tags_code);

  (* --- SHAPE LOGIC --- *)
  List.iter (fun line -> emit ("    " ^ line)) shape_lines;
  emit "}";
  emit_blank ()

(* -------------------------------------------------- *)
(* emit_force                                         *)
(* -------------------------------------------------- *)

let emit_force tenv (i : int) (f : force) =
  let fname = Printf.sprintf "force_%d" i in
  let p1, _p2, body_expr =
    match f.lambda with
    | Lambda (a, b, e) -> (a, b, e)
    | _ -> failwith "codegen: force must have a Lambda node"
  in
  emit (Printf.sprintf "# force function %d" i);
  emit (Printf.sprintf "def %s(%s, time):" fname p1);
  emit (Printf.sprintf "    return %s" (emit_expr tenv body_expr));
  emit_blank ();
  (fname, f.targets)

(* -------------------------------------------------- *)
(* emit_simulation — the main while loop              *)
(* -------------------------------------------------- *)

let emit_simulation tenv (r : run) (bodies : body list)
    (forces : (string * string list option) list) =
  let dyn = List.filter (fun b -> b.body_type = Dynamic) bodies in

  emit "# ---- simulation loop ----";
  emit (Printf.sprintf "dt    = %s" (emit_expr tenv r.dt));
  emit (Printf.sprintf "steps = int(%s)" (emit_expr tenv r.steps));
  emit "step  = 0";
  emit "time  = 0.0";
  emit "_active_collisions = set()";
  emit_blank ();
  emit "running = True";
  emit "while running and step < steps:";
  emit "    step += 1";
  emit "    time  = step * dt";
  emit_blank ();

  (* quit event *)
  emit "    for event in pygame.event.get():";
  emit "        if event.type == pygame.QUIT:";
  emit "            pygame.quit()";
  emit "            sys.exit()";
  emit_blank ();

  (* apply forces *)
  emit "    # reset forces";
  List.iter
    (fun b -> emit (Printf.sprintf "    %s[\"force\"] = [0.0, 0.0]" b.name))
    bodies;
  emit_blank ();

  emit "    # apply forces";
  List.iter
    (fun (fname, targets) ->
      let target_names =
        match targets with
        | None -> List.map (fun b -> b.name) dyn
        | Some names -> names
      in
      List.iter
        (fun bname ->
          emit (Printf.sprintf "    fx, fy = %s(%s, time)" fname bname);

          (* accumulate force *)
          emit (Printf.sprintf "    if %s[\"type\"] == \"dynamic\":" bname);
          emit (Printf.sprintf "        %s[\"force\"][0] += fx" bname);
          emit (Printf.sprintf "        %s[\"force\"][1] += fy" bname))
        target_names)
    forces;
  emit_blank ();

  emit "    # compute acceleration";
  List.iter
    (fun b ->
      emit (Printf.sprintf "    if %s[\"type\"] == \"dynamic\":" b.name);
      emit
        (Printf.sprintf
           "        %s[\"accel\"][0] = %s[\"force\"][0] / %s[\"mass\"]" b.name
           b.name b.name);
      emit
        (Printf.sprintf
           "        %s[\"accel\"][1] = %s[\"force\"][1] / %s[\"mass\"]" b.name
           b.name b.name))
    dyn;
  emit_blank ();

  emit "    # update velocity";
  List.iter
    (fun b ->
      emit
        (Printf.sprintf "    %s[\"vel\"][0] += %s[\"accel\"][0] * dt" b.name
           b.name);
      emit
        (Printf.sprintf "    %s[\"vel\"][1] += %s[\"accel\"][1] * dt" b.name
           b.name))
    dyn;
  emit_blank ();

  (* update positions *)
  emit "    # update positions";
  List.iter
    (fun b ->
      emit
        (Printf.sprintf "    %s[\"pos\"][0] += %s[\"vel\"][0] * dt" b.name
           b.name);
      emit
        (Printf.sprintf "    %s[\"pos\"][1] += %s[\"vel\"][1] * dt" b.name
           b.name))
    dyn;

  emit "    # collision detection and elastic response";
  emit
    ("    _bodies = ["
    ^ String.concat ", " (List.map (fun b -> b.name) bodies)
    ^ "]");
  (* detect overlaps BEFORE physics resolution moves bodies apart *)
  emit "    _collided_this_step = set()";
  emit "    for _i in range(len(_bodies)):";
  emit "        for _j in range(_i+1, len(_bodies)):";
  emit "            _ba=_bodies[_i]; _bb=_bodies[_j]";
  emit
    "            if _ba[\"type\"]==\"static\" and _bb[\"type\"]==\"static\": \
     continue";
  emit "            _hit=False";
  emit
    "            if _ba[\"shape\"]==\"circle\" and _bb[\"shape\"]==\"circle\":";
  emit
    "                _ddx=_bb[\"pos\"][0]-_ba[\"pos\"][0]; \
     _ddy=_bb[\"pos\"][1]-_ba[\"pos\"][1]";
  emit
    "                _hit=(_ddx*_ddx+_ddy*_ddy)**0.5 < \
     _ba[\"radius\"]+_bb[\"radius\"]";
  emit
    "            elif _ba[\"shape\"]==\"rectangle\" and \
     _bb[\"shape\"]==\"rectangle\":";
  emit
    "                \
     _hit=(abs(_bb[\"pos\"][0]-_ba[\"pos\"][0])<(_ba[\"width\"]+_bb[\"width\"])/2 \
     and \
     abs(_bb[\"pos\"][1]-_ba[\"pos\"][1])<(_ba[\"height\"]+_bb[\"height\"])/2)";
  emit "            else:";
  emit
    "                _cc,_rr=(_ba,_bb) if _ba[\"shape\"]==\"circle\" else \
     (_bb,_ba)";
  emit
    "                \
     _cx2=max(_rr[\"pos\"][0]-_rr[\"width\"]/2,min(_cc[\"pos\"][0],_rr[\"pos\"][0]+_rr[\"width\"]/2))";
  emit
    "                \
     _cy2=max(_rr[\"pos\"][1]-_rr[\"height\"]/2,min(_cc[\"pos\"][1],_rr[\"pos\"][1]+_rr[\"height\"]/2))";
  emit "                _ddx=_cc[\"pos\"][0]-_cx2; _ddy=_cc[\"pos\"][1]-_cy2";
  emit "                _hit=(_ddx*_ddx+_ddy*_ddy)**0.5 < _cc[\"radius\"]";
  emit "            if _hit: _collided_this_step.add((id(_ba),id(_bb)))";
  emit_blank ();
  emit "    for _i in range(len(_bodies)):";
  emit "        for _j in range(_i+1, len(_bodies)):";
  emit "            _b1 = _bodies[_i]";
  emit "            _b2 = _bodies[_j]";
  emit "            _e=(_b1[\"restitution\"]+_b2[\"restitution\"])/2";
  emit
    "            if _b1[\"type\"] == \"static\" and _b2[\"type\"] == \
     \"static\":";
  emit "                continue";
  emit_blank ();

  (* ---- circle-circle ---- *)
  emit
    "            if _b1[\"shape\"] == \"circle\" and _b2[\"shape\"] == \
     \"circle\":";
  emit "                _dx = _b2[\"pos\"][0] - _b1[\"pos\"][0]";
  emit "                _dy = _b2[\"pos\"][1] - _b1[\"pos\"][1]";
  emit "                _dist = (_dx*_dx + _dy*_dy) ** 0.5";
  emit "                _min_d = _b1[\"radius\"] + _b2[\"radius\"]";
  emit "                if 0 < _dist < _min_d:";
  emit "                    _nx, _ny = _dx / _dist, _dy / _dist";
  emit "                    _v1n = _b1[\"vel\"][0]*_nx + _b1[\"vel\"][1]*_ny";
  emit "                    _v2n = _b2[\"vel\"][0]*_nx + _b2[\"vel\"][1]*_ny";
  emit "                    if _v1n - _v2n > 0:";
  emit "                        _overlap = _min_d - _dist";
  emit
    "                        if _b1[\"type\"] == \"dynamic\" and _b2[\"type\"] \
     == \"dynamic\":";
  emit "                            _b1[\"pos\"][0] -= _nx * _overlap * 0.5";
  emit "                            _b1[\"pos\"][1] -= _ny * _overlap * 0.5";
  emit "                            _b2[\"pos\"][0] += _nx * _overlap * 0.5";
  emit "                            _b2[\"pos\"][1] += _ny * _overlap * 0.5";
  emit "                        elif _b1[\"type\"] == \"dynamic\":";
  emit "                            _b1[\"pos\"][0] -= _nx * _overlap";
  emit "                            _b1[\"pos\"][1] -= _ny * _overlap";
  emit "                        else:";
  emit "                            _b2[\"pos\"][0] += _nx * _overlap";
  emit "                            _b2[\"pos\"][1] += _ny * _overlap";
  emit
    "                        _m1 = _b1[\"mass\"] if _b1[\"type\"] == \
     \"dynamic\" else 1e12";
  emit
    "                        _m2 = _b2[\"mass\"] if _b2[\"type\"] == \
     \"dynamic\" else 1e12";
  emit
    "                        _nv1 = (_v1n*(_m1 - _e*_m2) + (1+_e)*_m2*_v2n) / \
     (_m1+_m2)";
  emit
    "                        _nv2 = (_v2n*(_m2 - _e*_m1) + (1+_e)*_m1*_v1n) / \
     (_m1+_m2)";
  emit "                        _b1[\"vel\"][0] += (_nv1 - _v1n) * _nx";
  emit "                        _b1[\"vel\"][1] += (_nv1 - _v1n) * _ny";
  emit "                        _b2[\"vel\"][0] += (_nv2 - _v2n) * _nx";
  emit "                        _b2[\"vel\"][1] += (_nv2 - _v2n) * _ny";

  (* ---- rect-rect ---- *)
  emit
    "            elif _b1[\"shape\"] == \"rectangle\" and _b2[\"shape\"] == \
     \"rectangle\":";
  emit "                _dx = _b2[\"pos\"][0] - _b1[\"pos\"][0]";
  emit "                _dy = _b2[\"pos\"][1] - _b1[\"pos\"][1]";
  emit "                _ox = (_b1[\"width\"] + _b2[\"width\"]) / 2 - abs(_dx)";
  emit
    "                _oy = (_b1[\"height\"] + _b2[\"height\"]) / 2 - abs(_dy)";
  emit "                if _ox > 0 and _oy > 0:";
  emit
    "                    _nx, _ny = (1.0 if _dx > 0 else -1.0, 0.0) if _ox < \
     _oy else (0.0, 1.0 if _dy > 0 else -1.0)";
  emit "                    _overlap = _ox if _ox < _oy else _oy";
  emit "                    _v1n = _b1[\"vel\"][0]*_nx + _b1[\"vel\"][1]*_ny";
  emit "                    _v2n = _b2[\"vel\"][0]*_nx + _b2[\"vel\"][1]*_ny";
  emit "                    if _v1n - _v2n > 0:";
  emit
    "                        if _b1[\"type\"] == \"dynamic\" and _b2[\"type\"] \
     == \"dynamic\":";
  emit "                            _b1[\"pos\"][0] -= _nx * _overlap * 0.5";
  emit "                            _b1[\"pos\"][1] -= _ny * _overlap * 0.5";
  emit "                            _b2[\"pos\"][0] += _nx * _overlap * 0.5";
  emit "                            _b2[\"pos\"][1] += _ny * _overlap * 0.5";
  emit "                        elif _b1[\"type\"] == \"dynamic\":";
  emit "                            _b1[\"pos\"][0] -= _nx * _overlap";
  emit "                            _b1[\"pos\"][1] -= _ny * _overlap";
  emit "                        else:";
  emit "                            _b2[\"pos\"][0] += _nx * _overlap";
  emit "                            _b2[\"pos\"][1] += _ny * _overlap";
  emit
    "                        _m1, _m2 = (_b1[\"mass\"] if _b1[\"type\"] == \
     \"dynamic\" else 1e12, _b2[\"mass\"] if _b2[\"type\"] == \"dynamic\" else \
     1e12)";
  emit
    "                        _nv1 = (_v1n*(_m1 - _e*_m2) + (1+_e)*_m2*_v2n) / \
     (_m1+_m2)";
  emit
    "                        _nv2 = (_v2n*(_m2 - _e*_m1) + (1+_e)*_m1*_v1n) / \
     (_m1+_m2)";
  emit "                        _b1[\"vel\"][0] += (_nv1 - _v1n) * _nx";
  emit "                        _b1[\"vel\"][1] += (_nv1 - _v1n) * _ny";
  emit "                        _b2[\"vel\"][0] += (_nv2 - _v2n) * _nx";
  emit "                        _b2[\"vel\"][1] += (_nv2 - _v2n) * _ny";

  (* ---- circle-rect ---- *)
  emit "            else:";
  emit "                if _b1[\"shape\"] == \"rectangle\": _b1, _b2 = _b2, _b1";
  emit
    "                _clx = max(_b2[\"pos\"][0]-_b2[\"width\"]/2, \
     min(_b1[\"pos\"][0], _b2[\"pos\"][0]+_b2[\"width\"]/2))";
  emit
    "                _cly = max(_b2[\"pos\"][1]-_b2[\"height\"]/2, \
     min(_b1[\"pos\"][1], _b2[\"pos\"][1]+_b2[\"height\"]/2))";
  emit
    "                _dx, _dy = _b1[\"pos\"][0] - _clx, _b1[\"pos\"][1] - _cly";
  emit "                _dist = (_dx*_dx + _dy*_dy)**0.5";
  emit "                if 0 < _dist < _b1[\"radius\"]:";
  emit "                    _nx, _ny = _dx / _dist, _dy / _dist";
  emit "                    _v1n = _b1[\"vel\"][0]*_nx + _b1[\"vel\"][1]*_ny";
  emit
    "                    _v2n = (_b2[\"vel\"][0]*_nx + _b2[\"vel\"][1]*_ny) if \
     _b2[\"type\"] == \"dynamic\" else 0.0";
  emit "                    if _v1n - _v2n < 0:";
  emit "                        _overlap = _b1[\"radius\"] - _dist";
  emit
    "                        if _b1[\"type\"] == \"dynamic\" and _b2[\"type\"] \
     == \"dynamic\":";
  emit
    "                            _b1[\"pos\"][0] += _nx * _overlap * 0.5; \
     _b1[\"pos\"][1] += _ny * _overlap * 0.5";
  emit
    "                            _b2[\"pos\"][0] -= _nx * _overlap * 0.5; \
     _b2[\"pos\"][1] -= _ny * _overlap * 0.5";
  emit "                        elif _b1[\"type\"] == \"dynamic\":";
  emit
    "                            _b1[\"pos\"][0] += _nx * _overlap; \
     _b1[\"pos\"][1] += _ny * _overlap";
  emit "                        else:";
  emit
    "                            _b2[\"pos\"][0] -= _nx * _overlap; \
     _b2[\"pos\"][1] -= _ny * _overlap";
  emit
    "                        _m1, _m2 = (_b1[\"mass\"] if _b1[\"type\"] == \
     \"dynamic\" else 1e12, _b2[\"mass\"] if _b2[\"type\"] == \"dynamic\" else \
     1e12)";
  emit
    "                        _nv1 = (_v1n*(_m1 - _e*_m2) + (1+_e)*_m2*_v2n) / \
     (_m1+_m2)";
  emit
    "                        _nv2 = (_v2n*(_m2 - _e*_m1) + (1+_e)*_m1*_v1n) / \
     (_m1+_m2)";
  emit
    "                        _b1[\"vel\"][0] += (_nv1 - _v1n) * _nx; \
     _b1[\"vel\"][1] += (_nv1 - _v1n) * _ny";
  emit
    "                        _b2[\"vel\"][0] += (_nv2 - _v2n) * _nx; \
     _b2[\"vel\"][1] += (_nv2 - _v2n) * _ny";
  emit_blank ();

  (* ---- on_collision handlers ---- *)
  (* Recursively collect OnCollision handlers, carrying any wrapping If condition *)
  let rec collect_collision_handlers outer_cond stmts =
    List.concat_map (function
      | OnCollision (v1, v2, _inner_cond, blk) ->
          [(v1, v2, outer_cond, blk)]
      | If (cond, blk, None) ->
          collect_collision_handlers (Some cond) blk
      | If (cond, blk, Some eblk) ->
          collect_collision_handlers (Some cond) blk @
          collect_collision_handlers (Some (Not cond)) eblk
      | _ -> [])
    stmts
  in
  let collision_handlers = collect_collision_handlers None r.body in

  (* We need to map Python dict references back to source names.
     Emit a reverse-lookup dict: _body_names[id(dict)] = "name" *)
  if collision_handlers <> [] then begin
    emit "    # on_collision dispatch";
    emit
      (Printf.sprintf "    _body_names = {id(%s): \"%s\"%s}"
         (List.hd bodies).name (List.hd bodies).name
         (List.fold_left
            (fun acc b -> acc ^ Printf.sprintf ", id(%s): \"%s\"" b.name b.name)
            "" (List.tl bodies)));
    emit "    for _i in range(len(_bodies)):";
    emit "        for _j in range(_i+1, len(_bodies)):";
    emit "            _b1c = _bodies[_i]";
    emit "            _b2c = _bodies[_j]";
    emit "            if _b1c is _b2c: continue";
    (* detect collision the same way as above — reuse overlap check *)
    emit "            _pair = (id(_b1c), id(_b2c))";
    emit "            _colliding = _pair in _collided_this_step";
    emit "            _was = _pair in _active_collisions";
    emit "            if _colliding: _active_collisions.add(_pair)";
    emit "            else: _active_collisions.discard(_pair)";
    emit "            if _colliding and not _was:";
    (* For each handler, match by identity in both orderings — never rebind
      the global body variable, just gate on whether this pair matches. *)
    List.iter
      (fun (v1, v2, cond_opt, blk) ->
        (* This is the line that was missing from your actual logic! *)
        emit
          (Printf.sprintf
             "                if (id(_b1c)==id(%s) and id(_b2c)==id(%s)):" v1 v2);
        emit (Printf.sprintf "                    %s, %s = _b1c, _b2c" v1 v2);

        (match cond_opt with
        | None -> List.iter (emit_stmt tenv "                    ") blk
        | Some cond ->
            emit
              (Printf.sprintf "                    if %s:" (emit_expr tenv cond));
            List.iter (emit_stmt tenv "                        ") blk);

        (* And the swap case *)
        emit
          (Printf.sprintf
             "                elif (id(_b1c)==id(%s) and id(_b2c)==id(%s)):" v2
             v1);
        emit (Printf.sprintf "                    %s, %s = _b2c, _b1c" v1 v2);

        match cond_opt with
        | None -> List.iter (emit_stmt tenv "                    ") blk
        | Some cond ->
            emit
              (Printf.sprintf "                    if %s:" (emit_expr tenv cond));
            List.iter (emit_stmt tenv "                        ") blk)
      collision_handlers;
    emit_blank ()
  end;

  (* run block statements — skip OnCollision, they were handled above *)
  let rec strip_collisions stmts =
    List.filter_map (function
      | OnCollision _ -> None
      | If (cond, blk, else_opt) ->
          let blk' = strip_collisions blk in
          let else_opt' = Option.map strip_collisions else_opt in
          if blk' = [] && else_opt' = None then None
          else Some (If (cond, blk', else_opt'))
      | s -> Some s)
    stmts
  in
  let non_collision_stmts = strip_collisions r.body 
  in
  if non_collision_stmts <> [] then begin
    emit "    # run block statements";
    List.iter (emit_stmt tenv "    ") non_collision_stmts;
    emit_blank ()
  end;

  (* draw *)
  emit "    # draw";
  emit "    screen.fill(BG_COLOUR)";
  List.iter
    (fun b ->
      let colour =
        match b.body_type with
        | Dynamic -> "DYNAMIC_COLOUR"
        | Static -> "STATIC_COLOUR"
      in
      emit (Printf.sprintf "    if %s[\"shape\"] == \"circle\":" b.name);
      emit
        (Printf.sprintf
           "        pygame.draw.circle(screen, %s, (int(%s[\"pos\"][0]), \
            HEIGHT - int(%s[\"pos\"][1])), int(%s[\"radius\"]))"
           colour b.name b.name b.name);

      emit (Printf.sprintf "    elif %s[\"shape\"] == \"rectangle\":" b.name);
      emit
        (Printf.sprintf
           "        rect = pygame.Rect(int(%s[\"pos\"][0] - %s[\"width\"] / \
            2), HEIGHT - int(%s[\"pos\"][1] + %s[\"height\"] / 2), \
            int(%s[\"width\"]), int(%s[\"height\"]))"
           b.name b.name b.name b.name b.name b.name);

      emit (Printf.sprintf "        pygame.draw.rect(screen, %s, rect)" colour))
    bodies;
  emit_blank ();
  emit "    pygame.display.flip()";
  emit "    clock.tick(int(1/dt))";
  emit_blank ();

  (* keep window open after simulation ends *)
  emit "# keep window open when done";
  emit "while True:";
  emit "    for event in pygame.event.get():";
  emit "        if event.type == pygame.QUIT:";
  emit "            pygame.quit()";
  emit "            sys.exit()"

(* -------------------------------------------------- *)
(* Main entry point                                   *)
(* -------------------------------------------------- *)

let generate (prog : program) : unit =
  Buffer.clear buf;
  let tenv : (string, Checker.ty) Hashtbl.t = Hashtbl.create 16 in

  (* 1. Get the names as a StringSet.t for the Checker.infer calls *)
  let bodies_set = Checker.get_body_set prog in

  (* 2. Initialize global types *)
  List.iter
    (function
      | Assign (n, e) ->
          Hashtbl.replace tenv n (Checker.infer tenv bodies_set prog e)
      | _ -> ())
    prog.globals;

  (* ... existing emit calls ... *)
  emit_header tenv prog.window;
  emit_globals tenv prog.globals;
  emit "# ---- bodies ----";
  List.iter (emit_body tenv) prog.bodies;
  emit "# ---- forces ----";
  let force_info = List.mapi (emit_force tenv) prog.forces in

  (* 3. Pass the original bodies list to the simulation loop *)
  emit_simulation tenv prog.run prog.bodies force_info;

  let code = get_code () in
  write_output code;
  print_endline "output.py written to generated/output.py"
(* -------------------------------------------------- *)
(* Hardcoded test program                             *)
(* -------------------------------------------------- *)

(* -------------------------------------------------- *)
(* Hardcoded test programs                            *)
(* -------------------------------------------------- *)

let test_program : program =
  {
    window = { width = Float 800.0; height = Float 600.0 };
    globals = [];
    bodies =
      [
        {
          name = "moon";
          body_type = Dynamic;
          mass = Some (Float 1.0);
          pos = Tuple (Float 200.0, Float 100.0);
          vel = Some (Tuple (Float 50.0, Float 0.0));
          shape = Circle (Float 15.0);
          restitution = Float 1.0;
          tags = [];
          properties = [];
        };
        {
          name = "earth";
          body_type = Static;
          mass = None;
          pos = Tuple (Float 400.0, Float 400.0);
          vel = None;
          shape = Circle (Float 40.0);
          restitution = Float 1.0;
          tags = [];
          properties = [];
        };
      ];
    forces =
      [
        {
          lambda =
            Lambda
              ( "b1",
                "b2",
                Tuple
                  ( Float 0.0,
                    Unary
                      ( Neg,
                        Binary (Float 9.8, Mul, BodyField (Ident "b1", Mass)) )
                  ) );
          targets = Some [ "moon" ];
          target_tags = None;
        };
      ];
    run = { steps = Float 3000.0; dt = Float 0.016; body = [] };
  }

let test_gravity : program =
  {
    window = { width = Float 800.0; height = Float 600.0 };
    globals = [];
    bodies =
      [
        {
          name = "ball";
          body_type = Dynamic;
          mass = Some (Float 1.0);
          pos = Tuple (Float 400.0, Float 50.0);
          vel = Some (Tuple (Float 0.0, Float 0.0));
          shape = Circle (Float 15.0);
          restitution = Float 1.0;
          tags = [];
          properties = [];
        };
        {
          name = "floor";
          body_type = Static;
          mass = None;
          pos = Tuple (Float 400.0, Float 570.0);
          vel = None;
          shape = Circle (Float 10.0);
          restitution = Float 1.0;
          tags = [];
          properties = [];
        };
      ];
    forces =
      [
        {
          lambda =
            Lambda
              ( "b1",
                "b2",
                Tuple
                  ( Float 0.0,
                    Unary
                      ( Neg,
                        Binary (Float 9.8, Mul, BodyField (Ident "b1", Mass)) )
                  ) );
          targets = Some [ "ball" ];
          target_tags = None;
        };
      ];
    run = { steps = Float 3000.0; dt = Float 0.016; body = [] };
  }

let test_two_balls : program =
  {
    window = { width = Float 800.0; height = Float 600.0 };
    globals = [];
    bodies =
      [
        {
          name = "ball1";
          body_type = Dynamic;
          mass = Some (Float 1.0);
          pos = Tuple (Float 100.0, Float 300.0);
          vel = Some (Tuple (Float 80.0, Float 0.0));
          shape = Circle (Float 20.0);
          restitution = Float 1.0;
          tags = [];
          properties = [];
        };
        {
          name = "ball2";
          body_type = Dynamic;
          mass = Some (Float 1.0);
          pos = Tuple (Float 700.0, Float 300.0);
          vel = Some (Tuple (Float 0.0, Float 0.0));
          shape = Circle (Float 20.0);
          restitution = Float 1.0;
          tags = [];
          properties = [];
        };
      ];
    forces =
      [
        {
          lambda =
            Lambda
              ( "b1",
                "b2",
                Tuple
                  ( Float 0.0,
                    Unary
                      ( Neg,
                        Binary (Float 9.8, Mul, BodyField (Ident "b1", Mass)) )
                  ) );
          targets = None;
          target_tags = None;
        };
      ];
    run = { steps = Float 3000.0; dt = Float 0.016; body = [] };
  }

let test_if_condition : program =
  {
    window = { width = Float 800.0; height = Float 600.0 };
    globals = [];
    bodies =
      [
        {
          name = "rocket";
          body_type = Dynamic;
          mass = Some (Float 1.0);
          pos = Tuple (Float 400.0, Float 500.0);
          vel = Some (Tuple (Float 0.0, Float 0.0));
          shape = Circle (Float 12.0);
          restitution = Float 1.0;
          tags = [];
          properties = [];
        };
      ];
    forces =
      [
        {
          lambda =
            Lambda
              ( "b1",
                "b2",
                IfExpr
                  ( Binary (Ident "time", Lt, Float 2.0),
                    Tuple (Float 0.0, Float 50.0),
                    Tuple
                      ( Float 0.0,
                        Unary
                          ( Neg,
                            Binary (Float 9.8, Mul, BodyField (Ident "b1", Mass))
                          ) ) ) );
          targets = Some [ "rocket" ];
          target_tags = None;
        };
      ];
    run = { steps = Float 5000.0; dt = Float 0.016; body = [] };
  }

let test_globals : program =
  {
    window = { width = Float 800.0; height = Float 600.0 };
    globals = [ Assign ("gravity", Float 9.8); Assign ("drag", Float 0.1) ];
    bodies =
      [
        {
          name = "planet";
          body_type = Dynamic;
          mass = Some (Float 2.0);
          pos = Tuple (Float 300.0, Float 100.0);
          vel = Some (Tuple (Float 30.0, Float 0.0));
          shape = Circle (Float 18.0);
          restitution = Float 1.0;
          tags = [];
          properties = [];
        };
        {
          name = "sun";
          body_type = Static;
          mass = None;
          pos = Tuple (Float 400.0, Float 300.0);
          vel = None;
          shape = Circle (Float 35.0);
          restitution = Float 1.0;
          tags = [];
          properties = [];
        };
      ];
    forces =
      [
        {
          lambda =
            Lambda
              ( "b1",
                "b2",
                Tuple
                  ( Float 0.0,
                    Unary
                      ( Neg,
                        Binary
                          (Ident "gravity", Mul, BodyField (Ident "b1", Mass))
                      ) ) );
          targets = Some [ "planet" ];
          target_tags = None;
        };
      ];
    run = { steps = Float 3000.0; dt = Float 0.016; body = [] };
  }

(* Change this line to switch between tests *)
let () = generate test_two_balls
