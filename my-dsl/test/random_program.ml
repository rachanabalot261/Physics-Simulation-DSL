(* Random PhySim programs for the tests. Most of them are correct. Now and then
   an expression has the wrong type, so that the checker has work to do. *)

open My_dsl
open Ast
open Checker

let pick options = List.nth options (Random.int (List.length options))
let chance percent = Random.int 100 < percent

(* What an expression may use: variables with their types, and for each body the
   types of its fields and properties *)
type scope = {
  vars : (string * ty) list;
  members : (string * (string * ty) list) list;
}

let fields =
  [
    ("pos", Pos);
    ("vel", Vel);
    ("mass", Mass);
    ("radius", Radius);
    ("width", Width);
    ("height", Height);
    ("force", Force);
    ("accel", Acceleration);
  ]

let access body name =
  match List.assoc_opt name fields with
  | Some field -> BodyField (body, field)
  | None -> PropAccess (body, name)

(* all expressions "body.member" of the wanted type *)
let members_of scope ty =
  List.concat_map
    (fun (body, members) ->
      List.filter (fun (_, t) -> t = ty) members
      |> List.map (fun (name, _) -> access (Ident body) name))
    scope.members

let number () = Float (pick [ 0.0; 0.5; 1.0; 2.0; 3.0; 7.25; 40.0; 1234.5678 ])
let word () = pick [ "a"; "red"; "two words"; "quote \" \\ \n end" ]

let rec expr scope depth ty =
  let ty = if chance 1 then pick [ TNum; TTuple; TBool; TStr; TBody ] else ty in
  let known =
    (List.filter (fun (_, t) -> t = ty) scope.vars
    |> List.map (fun (x, _) -> Ident x))
    @ members_of scope ty
  in
  let bodies = List.map (fun (b, _) -> Ident b) scope.members in
  if known <> [] && chance 35 then pick known
  else if depth = 0 then
    match ty with
    | TTuple -> Tuple (number (), number ())
    | TBool -> Bool (chance 50)
    | TStr -> Str (word ())
    | TBody when bodies <> [] -> pick bodies
    | _ -> number ()
  else
    let e = expr scope (depth - 1) in
    match ty with
    | TNum -> (
        match Random.int 9 with
        | 0 | 1 -> number ()
        | 2 -> Unary (pick [ Neg; Posv ], e TNum)
        | 3 | 4 -> Binary (e TNum, pick [ Add; Sub; Mul ], e TNum)
        | 5 -> Binary (e TNum, pick [ Div; Pow ], number ())
        | 6 -> Magnitude (e TTuple)
        | 7 -> Component (e TTuple, pick [ X; Y ])
        | _ -> IfExpr (e TBool, e TNum, e TNum))
    | TTuple -> (
        match Random.int 9 with
        | 0 | 1 -> Tuple (e TNum, e TNum)
        | 2 -> Unary (pick [ Neg; Posv ], e TTuple)
        | 3 -> Binary (e TTuple, pick [ Add; Sub ], e TTuple)
        | 4 -> Binary (e TNum, Mul, e TTuple)
        | 5 -> Binary (e TTuple, Mul, e TNum)
        | 6 -> Binary (e TTuple, Div, number ())
        | 7 -> pick [ PolarToRec (e TTuple); RecToPolar (e TTuple) ]
        | _ -> IfExpr (e TBool, e TTuple, e TTuple))
    | TBool -> (
        match Random.int 6 with
        | 0 -> Bool (chance 50)
        | 1 -> Not (e TBool)
        | 2 -> Logical (e TBool, pick [ And; Or ], e TBool)
        | 3 -> Binary (e TNum, pick [ Gt; Lt; Ge; Le ], e TNum)
        | 4 when bodies <> [] -> HasTag (e TBody, Str (word ()))
        | _ ->
            let ty = pick [ TNum; TTuple; TBool; TStr ] in
            Binary (e ty, pick [ Eq; Ne ], e ty))
    | TBody when bodies <> [] -> pick bodies
    | TStr -> Str (word ())
    | _ -> number ()

let some_type () = pick [ TNum; TNum; TTuple; TTuple; TBool; TStr ]

(* Names that also exist in Python must work too. *)
let names = [ "x"; "speed"; "max"; "math"; "length"; "abs"; "step_2"; "time_1" ]

let random_body scope name =
  let small = expr scope 1 in
  let dynamic = chance 60 in
  let properties =
    List.filter (fun _ -> chance 30) [ "energy"; "target"; "seen"; "list" ]
    |> List.map (fun p -> (p, small (some_type ())))
  in
  {
    name;
    body_type = (if dynamic then Dynamic else Static);
    mass = (if dynamic then Some (Float (pick [ 0.5; 1.0; 20.0 ])) else None);
    pos = Tuple (Float (Random.float 800.0), Float (Random.float 600.0));
    vel = (if dynamic then Some (small TTuple) else None);
    shape =
      (let size () = Float (1.0 +. Random.float 60.0) in
       if chance 50 then Circle (size ()) else Rectangle (size (), size ()));
    restitution = Float (pick [ 0.0; 0.5; 1.0 ]);
    tags = List.filter (fun _ -> chance 40) [ Str "a"; Str "red" ];
    properties;
  }

let members_of_body scope b =
  let env = Hashtbl.of_seq (List.to_seq scope.vars) in
  let own (p, e) = (p, infer env StringSet.empty e) in
  fields_of b @ List.map own b.properties

(* the scope for a variable that can be any body: what they all have *)
let with_any_body scope x =
  let shared =
    match scope.members with
    | [] -> []
    | (_, first) :: rest ->
        List.filter
          (fun m -> List.for_all (fun (_, members) -> List.mem m members) rest)
          first
  in
  let vars = List.remove_assoc x scope.vars in
  { vars; members = (x, shared) :: List.remove_assoc x scope.members }

let random_force scope bodies =
  let param = pick [ "b"; "max"; "ball" ] in
  let time = [ ("time", TNum); ("dt", TNum) ] in
  let inner = with_any_body { scope with vars = time @ scope.vars } param in
  let some_names = List.filter (fun _ -> chance 50) bodies in
  {
    lambda = Lambda (param, "time", expr inner 3 TTuple);
    targets =
      (if chance 40 then Some (List.map (fun b -> b.name) some_names) else None);
    target_tags =
      (if chance 30 then Some [ Str (pick [ "a"; "red"; "none" ]) ] else None);
  }

let rec random_block scope depth =
  let rec more scope n =
    if n = 0 then []
    else
      let stmt, scope = random_stmt scope depth in
      stmt :: more scope (n - 1)
  in
  more scope (Random.int 4)

(* a statement, and the scope for the statements after it *)
and random_stmt scope depth =
  let e = expr scope 2 in
  let body () = pick (List.map fst scope.members) in
  match Random.int (if depth = 0 then 5 else 8) with
  | 0 | 1 ->
      let x, ty =
        if scope.vars <> [] && chance 50 then pick scope.vars
        else
          let x = pick names in
          match List.assoc_opt x scope.vars with
          | Some ty -> (x, ty)
          | None -> (x, some_type ())
      in
      if x = "time" || x = "dt" then (Print [ e ty ], scope)
      else
        let vars = (x, ty) :: List.remove_assoc x scope.vars in
        (Assign (x, e ty), { scope with vars })
  | 2 -> (Print (List.init (Random.int 3) (fun _ -> e (some_type ()))), scope)
  | 3 -> (Impulse (Ident (body ()), e TTuple), scope)
  | 4 -> (
      match pick scope.members with
      | b, members -> (
          match
            List.filter (fun (m, _) -> not (List.mem_assoc m fields)) members
          with
          | [] -> (Print [ Ident b ], scope)
          | own ->
              let prop, ty = pick own in
              (PropAssign (Ident b, prop, e ty), scope)))
  | 5 ->
      let blk = random_block scope (depth - 1) in
      let else_blk =
        if chance 40 then Some (random_block scope (depth - 1)) else None
      in
      (If (e TBool, blk, else_blk), scope)
  | 6 ->
      let v = pick [ "p"; "q"; "min" ] in
      let inner = with_any_body scope v in
      let cond = if chance 50 then Some (expr inner 1 TBool) else None in
      (ForEach (v, cond, random_block inner (depth - 1)), scope)
  | _ ->
      let blk = random_block scope (depth - 1) in
      (OnCollision (body (), body (), blk), scope)

let random_program () =
  let globals, vars =
    List.fold_left
      (fun (globals, vars) x ->
        if chance 40 then
          let ty = some_type () in
          let e = expr { vars; members = [] } 2 ty in
          (globals @ [ Assign (x, e) ], (x, ty) :: vars)
        else (globals, vars))
      ([], []) names
  in
  let bodies =
    List.filter (fun _ -> chance 60) [ "wall"; "print_1"; "range_"; "zip" ]
    |> List.map (random_body { vars; members = [] })
  in
  let bodies = random_body { vars; members = [] } "ball" :: bodies in
  let scope =
    let members_of b = (b.name, members_of_body { vars; members = [] } b) in
    { vars; members = List.map members_of bodies }
  in
  let forces = List.init (Random.int 3) (fun _ -> random_force scope bodies) in
  let inner = { scope with vars = ("time", TNum) :: ("dt", TNum) :: vars } in
  {
    window = { width = Float 200.0; height = Float 150.0 };
    globals;
    bodies;
    forces;
    run =
      {
        steps = Float 30.0;
        dt = Float 0.016;
        body = List.concat (List.init 3 (fun _ -> random_block inner 2));
      };
  }
