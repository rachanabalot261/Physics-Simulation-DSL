(* Where something is written in the source text. Lines and columns start at 1,
   [len] is a number of characters. *)
type t = { line : int; col : int; len : int }

(* The syntax tree itself has no places in it, so that two trees can be compared
   with [=]. The parser keeps the places beside the tree, in these two lists.
   They are searched by address ([==], List.assq): the name "ball" may be
   written ten times, but each time it is another string in memory. *)
type table = { names : (string * t) list; exprs : (Ast.expr * t) list }

let of_name table name = List.assq_opt name table.names
let of_expr table expr = List.assq_opt expr table.exprs
