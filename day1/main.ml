let input =
  In_channel.with_open_text Sys.argv.(1) @@ fun ic -> In_channel.input_lines ic

let input =
  let ints = List.map int_of_string input in
  List.sort_uniq compare ints
  |> List.map (fun x -> (x, List.filter (fun y -> y = x) ints |> List.length))
  |> List.sort (fun (_, j1) (_, j2) -> compare j2 j1)

let process = function
  | b1 :: b2 :: b3 :: _ -> fst b1 * fst b2 * fst b3
  | _ -> 0

let () = Printf.printf "part 1: %i\n" (process input)
let () = Printf.printf "part 2: %i\n" (process (List.rev input))
