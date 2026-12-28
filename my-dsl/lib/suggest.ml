(* "Did you mean ...?" for misspelled names *)

(* How many letters must be added, removed, changed or swapped with their
   neighbour to turn [a] into [b]. d.(i).(j) is the answer for the first [i]
   letters of [a] and the first [j] letters of [b]. *)
let distance a b =
  let n = String.length a and m = String.length b in
  let d = Array.make_matrix (n + 1) (m + 1) 0 in
  for i = 0 to n do
    for j = 0 to m do
      d.(i).(j) <-
        (if i = 0 then j
         else if j = 0 then i
         else
           let change = if a.[i - 1] = b.[j - 1] then 0 else 1 in
           let best =
             min
               (d.(i - 1).(j - 1) + change)
               (1 + min d.(i - 1).(j) d.(i).(j - 1))
           in
           let swapped =
             i > 1 && j > 1 && a.[i - 1] = b.[j - 2] && a.[i - 2] = b.[j - 1]
           in
           if swapped then min best (1 + d.(i - 2).(j - 2)) else best)
    done
  done;
  d.(n).(m)

(* The known name that is nearest to [name], if it is near enough: one mistake
   for every three letters, and at least one letter must be right. *)
let nearest name known =
  let n = String.length name in
  let limit = max 1 (n / 3) in
  let near other = abs (n - String.length other) <= limit && n > 1 && n < 50 in
  List.filter near known
  |> List.map (fun other -> (distance name other, other))
  |> List.filter (fun (d, _) -> 0 < d && d <= limit)
  |> List.sort compare
  |> function
  | (_, best) :: _ -> Some best
  | [] -> None

(* The same as text that can be put behind a message *)
let hint name known =
  match nearest name known with
  | Some best -> Printf.sprintf " Did you mean '%s'?" best
  | None -> ""
