let input =
  In_channel.with_open_text Sys.argv.(1) @@ fun ic -> In_channel.input_lines ic

type coord = { y : int; x : int }

module CoordMap = Map.Make (struct
  type t = coord

  let compare = compare
end)

let forest =
  input
  |> List.mapi (fun y line ->
      List.init (String.length line) (String.get line)
      |> List.mapi (fun x ch -> ({ y; x }, ch)))
  |> List.flatten |> CoordMap.of_list

let process ~aligned =
  let trees = CoordMap.filter (fun _ ch -> ch = '#') forest in
  CoordMap.fold
    (fun { y; x } _ acc ->
      let y' = y in
      let x' = x in
      let diag_trees =
        CoordMap.filter
          (fun { y; x } _ ->
            if aligned then
              y - y' = x - x'
              && x - x' > 0
              && CoordMap.find { y; x = x' } forest = '#'
              && CoordMap.find { y = y'; x } forest = '#'
            else
              let dy = y - y' in
              let dx = x - x' in
              dy > 0 && dx > 0
              && CoordMap.find_opt { y = y' + dx; x = x' - dy } forest
                 |> Option.value ~default:' ' = '#'
              && CoordMap.find_opt { y = y' + dx + dy; x = x' - dy + dx } forest
                 |> Option.value ~default:' ' = '#')
          trees
      in
      acc + CoordMap.cardinal diag_trees)
    trees 0

let () = Printf.printf "part 1: %i\n" (process ~aligned:true)

let () =
  Printf.printf "part 2: %i\n" (process ~aligned:true + process ~aligned:false)
