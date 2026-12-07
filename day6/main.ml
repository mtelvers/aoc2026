let input =
  In_channel.with_open_text Sys.argv.(1) @@ fun ic -> In_channel.input_lines ic

module IntMap = Map.Make (Int)

let input =
  List.map
    (fun s ->
      let l = String.split_on_char '-' s in
      let n = String.split_on_char ',' (String.concat "" (List.tl l)) in
      (int_of_string (List.hd l), List.map int_of_string n))
    input
  |> IntMap.of_list

let maximum =
  IntMap.fold
    (fun k v acc ->
      let acc = List.fold_left max acc v in
      if k > acc then k else acc)
    input 0

let rec loop acc n =
  if n > maximum then acc
  else
    let mentions =
      input
      |> IntMap.filter (fun _ v -> List.mem n v)
      |> IntMap.bindings |> List.split |> fst
    in
    let all_mentions =
      match IntMap.find_opt n input with
      | Some key -> key @ mentions
      | None -> mentions
    in
    if List.is_empty all_mentions then loop acc (n + 1)
    else loop (IntMap.add n all_mentions acc) (n + 1)

let all = loop IntMap.empty 1
let edges = IntMap.filter (fun _ v -> List.length v = 3) all
let middles = IntMap.filter (fun _ v -> List.length v = 4) all
let () = Printf.printf "graph day6 {\n"

let () =
  IntMap.iter
    (fun k v ->
      Printf.printf "%i -- " k;
      List.iter (fun i -> Printf.printf "%i, " i) v;
      Printf.printf "\n")
    all

let () = Printf.printf "}\n"

let rec loop edge middle =
  if IntMap.cardinal middle = 1 then [ middle ]
  else
    let a, b =
      IntMap.partition
        (fun _ v ->
          List.fold_left (fun acc v -> acc || IntMap.mem v edge) false v)
        middle
    in
    a :: loop a b

let rings = loop edges middles
let corners = IntMap.filter (fun _ v -> List.length v = 2) all
let rings = IntMap.union (fun _ x _ -> Some x) edges corners :: rings
let corner, _ = IntMap.choose corners

let _, seen =
  List.fold_left
    (fun (entry, seen) ring ->
      let rec loop seen n =
        let minustwo =
          match seen with
          | _ :: pp :: _ -> IntMap.find pp all
          | [] | [ _ ] -> []
        in
        let options =
          IntMap.find n ring
          |> List.filter_map (fun i ->
              if List.mem i minustwo then None
              else if List.mem i seen then None
              else if IntMap.mem i ring then Some i
              else None)
        in
        if List.length options >= 1 then
          let next = List.hd options in
          loop (n :: seen) next
        else
          let q =
            IntMap.find n ring |> List.filter (fun i -> not (List.mem i seen))
          in
          if List.length q > 0 then (List.hd q, n :: seen) else (0, n :: seen)
      in
      loop seen entry)
    (corner, []) rings

type coord = { y : int; x : int } [@@warning "-69"]

module CoordMap = Map.Make (struct
  type t = coord

  let compare = compare
end)

let spiralize n data =
  let rec loop x y dx dy len left turn acc = function
    | [] -> List.rev acc
    | _ when len <= 0 -> List.rev acc
    | v :: rest when left > 0 ->
        let x = x + dx and y = y + dy in
        loop x y dx dy len (left - 1) turn (({ y; x }, v) :: acc) rest
    | data ->
        let len = if turn mod 2 = 0 then len - 1 else len in
        loop x y (-dy) dx len len (turn + 1) acc data
  in
  loop (-1) 0 1 0 n n 0 [] data

let spiral = spiralize 41 (List.rev seen) |> CoordMap.of_list
let id1 = { y = 30; x = 47 }
let id2 = { y = 59; x = 29 }
let id3 = { y = 35; x = 56 }

let rec diffs = function
  | i1 :: i2 :: tl -> { y = i1.y - i2.y; x = i1.x - i2.x } :: diffs (i2 :: tl)
  | _ -> []

let required = diffs [ id1; id2; id3 ]

let rotate_cw n m =
  CoordMap.fold
    (fun { x; y } v acc -> CoordMap.add { x = n - 1 - y; y = x } v acc)
    m CoordMap.empty

let rotate m =
  CoordMap.fold
    (fun { y; x } v acc -> CoordMap.add { y = x; x = y } v acc)
    m CoordMap.empty

let all_variants n m =
  let rec rots k m = if k = 0 then [] else m :: rots (k - 1) (rotate_cw n m) in
  let cw = rots 4 m in
  cw @ List.map rotate cw

let all = all_variants 41 spiral

let the_spiral =
  List.fold_left
    (fun acc spiral ->
      let id_coords =
        List.map
          (fun id ->
            CoordMap.filter (fun _ v -> v = id) spiral |> CoordMap.choose |> fst)
          [ 1; 2; 3 ]
        |> diffs
      in
      if List.compare compare required id_coords = 0 then spiral else acc)
    CoordMap.empty all

let () =
  for y = 0 to 40 do
    for x = 0 to 40 do
      match CoordMap.find_opt { y; x } the_spiral with
      | Some i -> Printf.printf "%4i " i
      | None -> Printf.printf "XXXX "
    done;
    Printf.printf "\n"
  done

let { y; x } =
  List.map
    (fun id ->
      CoordMap.filter (fun _ v -> v = id) the_spiral |> CoordMap.choose |> fst)
    [ 2026; 1 ]
  |> diffs |> List.hd

let () = Printf.printf "part 2: (%i,%i)\n" (47 + x) (30 + y)
