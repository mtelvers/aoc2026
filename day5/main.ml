let input =
  In_channel.with_open_text Sys.argv.(1) @@ fun ic -> In_channel.input_lines ic

let buttons = String.concat "" input |> String.split_on_char ' '
let explode s = List.init (String.length s) (String.get s)
let to_digit ch = Char.code ch - Char.code '0'

let calculator btn v =
  match explode btn with
  | '[' :: n :: ']' :: _ -> (v * 10) + to_digit n
  | '[' :: '*' :: n :: ']' :: _ -> v * to_digit n
  | '[' :: '/' :: n :: ']' :: _ -> v / to_digit n
  | '[' :: n :: '-' :: '>' :: m :: ']' :: _ ->
      string_of_int v
      |> String.map (fun c -> if c = n then m else c)
      |> int_of_string
  | '[' :: 'o' :: 'c' :: 't' :: ']' :: _ ->
      Printf.sprintf "%o" v |> int_of_string
  | '[' :: 'b' :: 'k' :: 's' :: 'p' :: ']' :: _ ->
      let s = string_of_int v in
      let l = String.length s in
      if l > 1 then String.sub s 0 (l - 1) |> int_of_string else 0
  | '[' :: 'n' :: 'o' :: 'p' :: ']' :: _ -> v
  | _ -> 0

module IntSet = Set.Make (Int)

let rec recurse acc v max_depth d =
  if d < max_depth then
    List.fold_left
      (fun acc b -> recurse acc (calculator b v) max_depth (d + 1))
      (IntSet.add v acc) buttons
  else acc

let part1 = recurse IntSet.empty 0 4 0

let () =
  Printf.printf "part 1: %i\n" (IntSet.fold (fun v acc -> acc + v) part1 0)

let rec recurse acc v =
  if IntSet.mem v acc then acc
  else
    List.fold_left
      (fun acc b ->
        let x = calculator b v in
        if x < 10000 then recurse acc x else acc)
      (IntSet.add v acc) buttons

let part2 = recurse IntSet.empty 0

let () =
  Printf.printf "part 2: %i\n" (IntSet.fold (fun v acc -> acc + v) part2 0)
