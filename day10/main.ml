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

module StateSet = Set.Make (struct
  type t = coord list

  let compare = compare
end)

let step a d p =
  let np = { y = p.y + d.y; x = p.x + d.x } in
  match CoordMap.find_opt np a with Some ('S' | '.' | '@') -> np | _ -> p

let dist_to_s a =
  (* multi-source BFS from every S *)
  let ss =
    CoordMap.filter (fun _ v -> v = 'S') a |> CoordMap.bindings |> List.map fst
  in
  let rec go d dist = function
    | [] -> dist
    | fr ->
        let dist, next =
          List.fold_left
            (fun (dist, next) p ->
              List.fold_left
                (fun (dist, next) n ->
                  let q = { y = p.y + n.y; x = p.x + n.x } in
                  match CoordMap.find_opt q a with
                  | Some ('S' | '.' | '@') when not (CoordMap.mem q dist) ->
                      (CoordMap.add q (d + 1) dist, q :: next)
                  | _ -> (dist, next))
                (dist, next) neighbours)
            (dist, []) fr
        in
        go (d + 1) dist next
  in
  go 0 (List.fold_left (fun m p -> CoordMap.add p 0 m) CoordMap.empty ss) ss

module Q = Set.Make (struct
  type t = int * int * coord list

  let compare = compare
end)

let bfs a robots =
  let dist = dist_to_s a in
  let h st = List.fold_left (fun m p -> max m (CoordMap.find p dist)) 0 st in
  let rec loop seen q =
    let ((_, g, st) as e) = Q.min_elt q in
    let q = Q.remove e q in
    if h st = 0 then g
    else
      let seen, q =
        List.fold_left
          (fun (seen, q) d ->
            let st' = List.sort_uniq compare (List.map (step a d) st) in
            if StateSet.mem st' seen then (seen, q)
            else (StateSet.add st' seen, Q.add (g + 1 + h st', g + 1, st') q))
          (seen, q) neighbours
      in
      loop seen q
  in
  let start = List.sort_uniq compare robots in
  loop (StateSet.singleton start) (Q.singleton (h start, 0, start))

let part2 =
  List.fold_left
    (fun acc a ->
      let robots =
        CoordMap.filter (fun _ v -> v = '@') a
        |> CoordMap.bindings |> List.map fst
      in
      let n = bfs a robots in
      Printf.printf "grid %i\n%!" n;
      acc * n)
    1 areas

let () = Printf.printf "part 2 %i\n" part2
