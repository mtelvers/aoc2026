let input =
  In_channel.with_open_text Sys.argv.(1) @@ fun ic -> In_channel.input_lines ic

type coord = { y : int; x : int }

module CoordMap = Map.Make (struct
  type t = coord

  let compare = compare
end)

type room = { r : char CoordMap.t; m : char CoordMap.t }

let paragraphs lines =
  let flush cur acc = if cur = [] then acc else List.rev cur :: acc in
  let rec loop cur acc = function
    | [] -> List.rev (flush cur acc)
    | l :: rest when String.trim l = "" -> loop [] (flush cur acc) rest
    | l :: rest -> loop (l :: cur) acc rest
  in
  loop [] [] lines

let to_map para =
  List.mapi
    (fun y line ->
      List.init (String.length line) (String.get line)
      |> List.mapi (fun x ch -> ({ y; x }, ch)))
    para
  |> List.flatten |> CoordMap.of_list

let len = List.find (fun l -> String.length l > 0 && l.[0] = '#') input |> String.length
let mid = len / 2

let door_cell = function
  | 'N' -> { y = 0; x = mid }
  | 'E' -> { y = mid; x = len - 1 }
  | 'S' -> { y = len - 1; x = mid }
  | _ -> { y = mid; x = 0 }

let mark_exits m =
  List.fold_left (fun acc d -> CoordMap.add (door_cell d) d acc) m [ 'N'; 'E'; 'S'; 'W' ]

let rooms =
  let rec loop = function
    | p1 :: p2 :: p3 :: tl ->
        ( String.get (String.concat "" p1) 6,
          { r = to_map p2; m = to_map p3 |> mark_exits } )
        :: loop tl
    | _ -> []
  in
  input |> paragraphs |> loop

let neighbours =
  [ { x = 0; y = -1 }; { x = 1; y = 0 }; { x = 0; y = 1 }; { x = -1; y = 0 } ]

let bfs m from =
  let rec loop frontier seen dist acc =
    if frontier = [] then acc
    else
      let acc =
        List.fold_left
          (fun acc p ->
            match CoordMap.find p m with
            | ('N' | 'E' | 'S' | 'W') as d -> (d, dist) :: acc
            | _ -> acc)
          acc frontier
      in
      let next =
        List.concat_map
          (fun p -> List.map (fun d -> { y = p.y + d.y; x = p.x + d.x }) neighbours)
          frontier
        |> List.sort_uniq compare
        |> List.filter (fun np ->
               (not (CoordMap.mem np seen))
               && match CoordMap.find_opt np m with
                  | Some '#' | None -> false
                  | Some _ -> true)
      in
      let seen = List.fold_left (fun s p -> CoordMap.add p () s) seen next in
      loop next seen (dist + 1) acc
  in
  let start = door_cell from in
  loop [ start ] (CoordMap.singleton start ()) 0 []

let through = function
  | 'N' -> ({ y = -1; x = 0 }, 'S')
  | 'E' -> ({ y = 0; x = 1 }, 'W')
  | 'S' -> ({ y = 1; x = 0 }, 'N')
  | _ -> ({ y = 0; x = -1 }, 'E')

module Queue = Set.Make (struct
  type t = int * coord * char

  let compare = compare
end)

module Seen = Set.Make (struct
  type t = coord * char

  let compare = compare
end)

let memo = Hashtbl.create 100

let rec cross id depth =
  match Hashtbl.find_opt memo (id, depth) with
  | Some table -> table
  | None ->
      let room = List.assoc id rooms in
      let table =
        List.concat_map
          (fun from ->
            let reached =
              if depth = 0 then bfs room.m from else dijkstra room.r depth from
            in
            List.map (fun (d, steps) -> ((from, d), steps)) reached)
          [ 'N'; 'E'; 'S'; 'W' ]
      in
      Hashtbl.add memo (id, depth) table;
      table

and dijkstra r depth from =
  let rec loop q seen acc =
    match Queue.min_elt_opt q with
    | None -> acc
    | Some ((steps, p, door) as e) ->
        let q = Queue.remove e q in
        if Seen.mem (p, door) seen then loop q seen acc
        else
          let seen = Seen.add (p, door) seen in
          let acc = if door_cell door = p then (door, steps) :: acc else acc in
          let inside =
            cross (CoordMap.find p r) (depth - 1)
            |> List.filter_map (fun ((f, t), c) ->
                   if f = door && t <> door then Some (steps + c, p, t) else None)
          in
          let d, facing = through door in
          let np = { y = p.y + d.y; x = p.x + d.x } in
          let outside =
            if CoordMap.mem np r then [ (steps + 1, np, facing) ] else []
          in
          loop (List.fold_right Queue.add (inside @ outside) q) seen acc
  in
  loop (Queue.singleton (0, door_cell from, from)) Seen.empty []

let expansions = try int_of_string Sys.argv.(2) with _ -> 8
let () = Printf.printf "%i\n" (List.assoc ('W', 'E') (cross 'T' (expansions + 1)))
