let input =
  In_channel.with_open_text Sys.argv.(1) @@ fun ic -> In_channel.input_lines ic

type coord = { y : int; x : int } [@@warning "-69"]

module CoordMap = Map.Make (struct
  type t = coord

  let compare = compare
end)

let neighbours =
  [ { x = 0; y = -1 }; { x = 1; y = 0 }; { x = 0; y = 1 }; { x = -1; y = 0 } ]

let rec loop x = function
  | "" :: tl -> x :: loop [] tl
  | l :: tl -> loop (x @ [ l ]) tl
  | [] -> [ x ]

let areas = loop [] input

let areas =
  List.map
    (fun a ->
      a
      |> List.mapi (fun y line ->
          List.init (String.length line) (String.get line)
          |> List.mapi (fun x ch -> ({ y; x }, ch)))
      |> List.flatten |> CoordMap.of_list)
    areas

let rec node a path =
  let p = List.hd path in
  if CoordMap.find p a = 'S' then List.length path - 1
  else
    let n =
      List.filter_map
        (fun d ->
          let np = { y = p.y + d.y; x = p.x + d.x } in
          match CoordMap.find_opt np a with
          | Some 'S' | Some '.' -> if List.mem np path then None else Some np
          | _ -> None)
        neighbours
    in
    let path_lens = List.map (fun np -> node a (np :: path)) n in
    if List.length path_lens > 0 then
      List.fold_left
        (fun acc len -> if len < acc then len else acc)
        (List.hd path_lens) (List.tl path_lens)
    else Int.max_int

let part1 =
  List.fold_left
    (fun acc a ->
      let robots = CoordMap.filter (fun _ v -> v = '@') a in
      let n = CoordMap.fold (fun r _ acc -> acc + node a [ r ]) robots 0 in
      acc * n)
    1 areas

let () = Printf.printf "part 1 %i\n" part1
