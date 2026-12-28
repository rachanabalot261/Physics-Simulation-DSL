(* Some editors on Windows put three invisible bytes in front of a text. *)
let read_file filename =
  let text = In_channel.with_open_text filename In_channel.input_all in
  if String.starts_with ~prefix:"\xef\xbb\xbf" text then
    String.sub text 3 (String.length text - 3)
  else text

let explode s = List.init (String.length s) (String.get s)

(* The shortest text that gives exactly the same number when it is read again,
   always with a point or an exponent: 1.0, 0.1, 123456.789, 1e+22 *)
let string_of_num v =
  let exact digits =
    let s = Printf.sprintf "%.*g" digits v in
    if float_of_string s = v then Some s else None
  in
  let s =
    match (exact 15, exact 16) with
    | Some s, _ | None, Some s -> s
    | None, None -> Printf.sprintf "%.17g" v
  in
  if String.contains s '.' || String.contains s 'e' then s else s ^ ".0"
