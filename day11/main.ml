let input =
  In_channel.with_open_text Sys.argv.(1) @@ fun ic -> In_channel.input_lines ic

let calc1 acc s =
  match String.split_on_char ' ' s with
  | "acc" :: "=" :: "acc" :: sign :: num1 :: "if" :: "acc" :: cond :: num2 :: _
    -> (
      let sign = if sign = "-" then -1 else 1 in
      let num1 = int_of_string num1 in
      let num2 = int_of_string num2 in
      match cond with
      | "<" -> if acc < num2 then acc + (sign * num1) else acc
      | ">" -> if acc > num2 then acc + (sign * num1) else acc
      | _ -> acc)
  | "acc" :: "=" :: num1 :: sign :: "acc" :: "if" :: "acc" :: cond :: num2 :: _
    -> (
      let sign = if sign = "-" then -1 else 1 in
      let num1 = int_of_string num1 in
      let num2 = int_of_string num2 in
      match cond with
      | "<" -> if acc < num2 then num1 + (sign * acc) else acc
      | ">" -> if acc > num2 then num1 + (sign * acc) else acc
      | _ -> acc)
  | "acc" :: "=" :: "acc" :: sign :: num1 :: _ ->
      let sign = if sign = "-" then -1 else 1 in
      let num1 = int_of_string num1 in
      acc + (sign * num1)
  | "acc" :: "=" :: num1 :: sign :: "acc" :: _ ->
      let sign = if sign = "-" then -1 else 1 in
      let num1 = int_of_string num1 in
      num1 + (sign * acc)
  | _ ->
      Printf.printf "unhandled %s\n" s;
      acc

let rec process1 l v =
  match l with l :: tl -> process1 tl (calc1 v l) | [] -> v

let () = Printf.printf "part 1: %i\n" (process1 input 2026)

(* Part 2: track N(y) = number of starting values that reach y, as a list of
   disjoint (lo, hi, count) intervals. Every step shifts/reflects pieces and
   adds them, so N stays piecewise constant with only a few pieces. *)
let inf = 1 lsl 60

let parse s =
  let g a sign b =
    match a with
    | "acc" ->
        let n = int_of_string b in
        let n = if sign = "-" then -n else n in
        fun (lo, hi) -> (lo + n, hi + n)
    | n ->
        let n = int_of_string n in
        if sign = "-" then fun (lo, hi) -> (n - hi, n - lo)
        else fun (lo, hi) -> (lo + n, hi + n)
  in
  match String.split_on_char ' ' s with
  | [ "acc"; "="; a; sign; b; "if"; "acc"; "<"; t ] ->
      (g a sign b, Some ((-inf, int_of_string t - 1), (int_of_string t, inf)))
  | [ "acc"; "="; a; sign; b; "if"; "acc"; ">"; t ] ->
      (g a sign b, Some ((int_of_string t + 1, inf), (-inf, int_of_string t)))
  | [ "acc"; "="; a; sign; b ] -> (g a sign b, None)
  | _ -> failwith ("unhandled " ^ s)

let inter (lo, hi) (a, b) =
  let lo = max lo a and hi = min hi b in
  if lo <= hi then Some (lo, hi) else None

(* Sum overlapping weighted intervals into disjoint ones *)
let normalise pieces =
  let events =
    List.concat_map (fun (lo, hi, c) -> [ (lo, c); (hi + 1, -c) ]) pieces
    |> List.sort compare
  in
  let rec go cur prev acc = function
    | [] -> List.rev acc
    | (x, d) :: tl ->
        let acc =
          if cur > 0 && x > prev then (prev, x - 1, cur) :: acc else acc
        in
        go (cur + d) x acc tl
  in
  go 0 (-inf) [] events

let step n s =
  let g, cond = parse s in
  List.concat_map
    (fun (lo, hi, c) ->
      match cond with
      | None ->
          let lo, hi = g (lo, hi) in
          [ (lo, hi, c) ]
      | Some (yes, no) ->
          let keep (lo, hi) = (lo, hi, c) in
          List.filter_map
            (fun x -> x)
            [
              Option.map keep (inter (lo, hi) no);
              Option.map (fun r -> keep (g r)) (inter (lo, hi) yes);
            ])
    n
  |> normalise

let part2 =
  List.fold_left step [ (-inf, inf, 1) ] input
  |> List.fold_left
       (fun acc (lo, hi, c) ->
         if lo <= 2026 && 2026 <= hi then acc + c else acc)
       0

let () = Printf.printf "part 2: %i\n" part2
