let input =
  In_channel.with_open_text Sys.argv.(1) @@ fun ic -> In_channel.input_lines ic

let prog = String.concat "" input
let waypoints = "roygbvroygbv"

let distance start ch =
  let rec loop i = if String.get waypoints i = ch then i else loop (i + 1) in
  loop (start + 1) - start

let rec process pc wc =
  if pc >= String.length prog then 0
  else
    let d = distance wc (String.get prog pc) in
    d + process (pc + 1) ((wc + d) mod 6)

let () = Printf.printf "part 1: %i\n" (process 0 0)
let explode s = List.init (String.length s) (String.get s)
let prog = explode prog
let bins = List.sort_uniq compare prog

module Bins = Map.Make (Char)

let bins =
  List.map (fun x -> (x, List.filter (fun y -> x = y) prog |> List.length)) bins
  |> Bins.of_list

let rec process st bins =
  let ch, dist =
    Bins.to_list bins
    |> List.map (fun (x, _) -> (x, distance st x))
    |> List.sort (fun (_, d1) (_, d2) -> compare d2 d1)
    |> List.hd
  in
  let bins =
    Bins.filter_map
      (fun k v ->
        if k = ch then if v > 1 then Some (v - 1) else None else Some v)
      bins
  in
  if Bins.is_empty bins then dist else dist + process ((st + dist) mod 6) bins

let () = Printf.printf "part 2: %i\n" (process 0 bins)
