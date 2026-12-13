let input =
  In_channel.with_open_text Sys.argv.(1) @@ fun ic -> In_channel.input_lines ic

type coord = { y : int; x : int } [@@warning "-69"]

module CoordMap = Map.Make (struct
  type t = coord

  let compare = compare
end)

let circuitboard =
  input
  |> List.mapi (fun y line ->
      List.init (String.length line) (String.get line)
      |> List.mapi (fun x ch -> ({ y; x }, ch)))
  |> List.flatten |> CoordMap.of_list

(* North, East, South, West  *)
let neighbours =
  [ { x = 0; y = -1 }; { x = 1; y = 0 }; { x = 0; y = 1 }; { x = -1; y = 0 } ]

let north = 1 lsl 0
let east = 1 lsl 1
let south = 1 lsl 2
let west = 1 lsl 3

type part = { nc : int; c : int; blocks : int list; conns : int list }
[@@warning "-69"]

let parts =
  [
    ( '#',
      {
        nc = north lor east lor south lor west;
        c = 0;
        blocks = [ 1; 1; 1; 1 ];
        conns = [ 0; 0; 0; 0 ];
      } );
    ( 'F',
      {
        nc = north lor west;
        c = east lor south;
        blocks = [ 0; 1; 1; 0 ];
        conns = [ 1; 0; 0; 1 ];
      } );
    ( '7',
      {
        nc = north lor east;
        c = west lor south;
        blocks = [ 0; 0; 1; 1 ];
        conns = [ 1; 1; 0; 0 ];
      } );
    ( 'L',
      {
        nc = west lor south;
        c = east lor north;
        blocks = [ 1; 1; 0; 0 ];
        conns = [ 0; 0; 1; 1 ];
      } );
    ( 'J',
      {
        nc = east lor south;
        c = west lor north;
        blocks = [ 1; 0; 0; 1 ];
        conns = [ 0; 1; 1; 0 ];
      } );
    ( '-',
      {
        nc = north lor south;
        c = east lor west;
        blocks = [ 1; 0; 1; 0 ];
        conns = [ 0; 1; 0; 1 ];
      } );
    ( '|',
      {
        nc = east lor west;
        c = north lor south;
        blocks = [ 0; 1; 0; 1 ];
        conns = [ 1; 0; 1; 0 ];
      } );
  ]

let print c =
  let m, _ = CoordMap.max_binding c in
  for y = 0 to m.y do
    for x = 0 to m.x do
      Printf.printf "%c" (CoordMap.find { y; x } c)
    done;
    Printf.printf "\n"
  done

let () = print circuitboard

let process ~edge ~side ~mask c =
  CoordMap.fold
    (fun p v acc ->
      match v with
      | '.' ->
          let r =
            List.mapi
              (fun i d ->
                match CoordMap.find_opt { y = p.y + d.y; x = p.x + d.x } c with
                | Some '#' | None -> edge lsl i
                | Some v -> (
                    match List.assoc_opt v parts with
                    | Some part -> List.nth (side part) i lsl i
                    | None -> 0))
              neighbours
            |> List.fold_left ( lor ) 0
          in
          if r > 0 then
            List.fold_left
              (fun acc (id, part) ->
                if mask part = r then CoordMap.add p id acc else acc)
              acc parts
          else acc
      | _ -> acc)
    c c

let process_blocks =
  process ~edge:1 ~side:(fun p -> p.blocks) ~mask:(fun p -> p.nc)

let process_joins =
  process ~edge:0 ~side:(fun p -> p.conns) ~mask:(fun p -> p.c)

let rec loop c1 =
  let c2 = process_blocks c1 in
  let c2 = process_joins c2 in
  if CoordMap.equal (fun x y -> x = y) c1 c2 then c1 else loop c2

let circuitboard = loop circuitboard
let () = print circuitboard

let cost c =
  CoordMap.fold
    (fun k v acc ->
      acc
      + (k.y + 1 + (k.x * 1000))
        *
        match v with
        | '|' -> 2
        | '-' -> 3
        | 'F' -> 5
        | '7' -> 7
        | 'L' -> 11
        | 'J' -> 13
        | _ -> 0)
    c 0

let part1 = cost circuitboard
let () = Printf.printf "part 1 = %i\n" part1
let traces = [ 'F'; '7'; 'L'; 'J'; '-'; '|' ]
let mask ch = match List.assoc_opt ch parts with Some p -> p.c | None -> 0

type uf = { parent : coord CoordMap.t; size : int CoordMap.t }

let rec find uf p =
  match CoordMap.find_opt p uf.parent with Some q -> find uf q | None -> p

let size uf p = CoordMap.find_opt p uf.size |> Option.value ~default:1

let union uf a b =
  let a = find uf a and b = find uf b in
  if a = b then (uf, true)
  else
    let a, b = if size uf a < size uf b then (a, b) else (b, a) in
    ( {
        parent = CoordMap.add a b uf.parent;
        size = CoordMap.add b (size uf a + size uf b) uf.size;
      },
      false )

let go c =
  let dirs = List.mapi (fun d n -> (d, n)) neighbours in
  let step p n = { y = p.y + n.y; x = p.x + n.x } in
  let opp d = 1 lsl ((d + 2) mod 4) in
  let fits g p mk =
    List.for_all
      (fun (d, n) ->
        let want = mk land (1 lsl d) <> 0 in
        match CoordMap.find_opt (step p n) g with
        | None -> not want
        | Some '.' -> true
        | Some v -> want = (mask v land opp d <> 0))
      dirs
  in
  let join g uf p only_later =
    let mk = mask (CoordMap.find p g) in
    List.fold_left
      (fun (uf, loops) (d, n) ->
        let q = step p n in
        match CoordMap.find_opt q g with
        | Some v
          when mk land (1 lsl d) <> 0
               && v <> '.'
               && ((not only_later) || compare q p > 0) ->
            let uf, closed = union uf p q in
            (uf, if closed then loops + 1 else loops)
        | _ -> (uf, loops))
      (uf, 0) dirs
  in
  let alive g p =
    List.for_all
      (fun n ->
        let q = step p n in
        CoordMap.find_opt q g <> Some '.'
        || List.exists (fun ch -> fits g q (mask ch)) traces)
      neighbours
  in
  let uf0, loops0 =
    CoordMap.fold
      (fun p v (uf, loops) ->
        if v = '.' || v = '#' then (uf, loops)
        else
          let uf, l = join c uf p true in
          (uf, loops + l))
      c
      ({ parent = CoordMap.empty; size = CoordMap.empty }, 0)
  in
  let rec solve g uf loops = function
    | [] -> if loops = 1 then Some g else None
    | p :: rest ->
        List.find_map
          (fun ch ->
            if not (fits g p (mask ch)) then None
            else
              let g = CoordMap.add p ch g in
              let uf, l = join g uf p false in
              let loops = loops + l in
              if (loops = 0 || (loops = 1 && rest = [])) && alive g p then
                solve g uf loops rest
              else None)
          traces
  in
  let todo =
    CoordMap.filter (fun _ v -> v = '.') c |> CoordMap.bindings |> List.map fst
  in
  if loops0 = 0 || (loops0 = 1 && todo = []) then solve c uf0 loops0 todo
  else None

let () =
  match go circuitboard with
  | Some c -> Printf.printf "part 2 = %i\n" (cost c)
  | None -> Printf.printf "no solution\n"
