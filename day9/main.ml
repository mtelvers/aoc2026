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

type part = { nc : int; c : int; blocks : int list; conns : int list } [@@warning "-69"]

let parts =
  [
    ( '#', { nc = north lor east lor south lor west; c = 0; blocks = [ 1; 1; 1; 1 ]; conns = [0;0;0;0] });
    ('F', { nc = north lor west; c = east lor south; blocks = [ 0; 1; 1; 0 ]; conns=[1;0;0;1] });
    ('7', { nc = north lor east; c = west lor south; blocks = [ 0; 0; 1; 1 ]; conns=[1;1;0;0] });
    ('L', { nc = west lor south; c = east lor north; blocks = [ 1; 1; 0; 0 ]; conns=[0;0;1;1] });
    ('J', { nc = east lor south; c = west lor north; blocks = [ 1; 0; 0; 1 ]; conns=[0;1;1;0] });
    ('-', { nc = north lor south; c = east lor west; blocks = [ 1; 0; 1; 0 ]; conns=[0;1;0;1] });
    ('|', { nc = east lor west; c = north lor south; blocks = [ 0; 1; 0; 1 ]; conns=[1;0;1;0] });
  ]

let print c =
        let m,_ = CoordMap.max_binding c in
  for y = 0 to m.y do
    for x = 0 to m.x do
      Printf.printf "%c" (CoordMap.find { y; x } c)
    done;
    Printf.printf "\n"
  done

let () = print circuitboard

let process_blocks c =
  CoordMap.fold
    (fun { y; x } v acc ->
      let py = y and px = x in
      let () = Printf.printf "(%i,%i)\n" px py in
      match v with
      | '.' ->
          let r =
            List.mapi
              (fun i d ->
                let dy = d.y and dx = d.x in
                match
                  CoordMap.find_opt { y = py + dy; x = px + dx } c
                with
                | Some '#' | None -> 1 lsl i
                | Some v when List.mem v [ 'F'; '7'; 'L'; 'J'; '-'; '|' ] ->
                    let part = List.assoc v parts in
                    Printf.printf "dir %i, part %c, x = %x\n" i v ((List.nth part.blocks i) lsl i);
                    (List.nth part.blocks i) lsl i
                (*
                                List.iter (fun (_id, part) ->
                                let x = part.nc land (1 lsl i) in
                                Printf.printf "x = %x\n" x ) parts ; 0
              *)
                | _ -> 0)
              neighbours
            |> List.fold_left (fun acc x -> acc lor x) 0
          in
          Printf.printf "blocks = %x\n" r;
          let choices = List.filter (fun (_, part) -> part.nc = r) parts in
          List.iter (fun (id, _) -> Printf.printf "set (%i,%i) to %c\n" px py id) choices;
          List.fold_left
            (fun acc (id, _) -> CoordMap.add { y = py; x = px } id acc)
            acc choices
      | _ -> acc)
    c c 

let process_joins c =
  CoordMap.fold
    (fun { y; x } v acc ->
      let py = y and px = x in
      let () = Printf.printf "(%i,%i)\n" px py in
      match v with
      | '.' ->
          let r =
            List.mapi
              (fun i d ->
                let dy = d.y and dx = d.x in
                match
                  CoordMap.find_opt { y = py + dy; x = px + dx } c
                with
                | Some v when List.mem v [ 'F'; '7'; 'L'; 'J'; '-'; '|' ] ->
                    let part = List.assoc v parts in
                    Printf.printf "dir %i, part %c, x = %x\n" i v ((List.nth part.conns i) lsl i);
                    (List.nth part.conns i) lsl i
                (*
                                List.iter (fun (_id, part) ->
                                let x = part.nc land (1 lsl i) in
                                Printf.printf "x = %x\n" x ) parts ; 0
              *)
                | _ -> 0)
              neighbours
            |> List.fold_left (fun acc x -> acc lor x) 0
          in
          Printf.printf "conns = %x\n" r;
          if r > 0 then
          let choices = List.filter (fun (_, part) -> part.c = r) parts in
          List.iter (fun (id, _) -> Printf.printf "set (%i,%i) to %c\n" px py id) choices;
          List.fold_left
            (fun acc (id, _) -> CoordMap.add { y = py; x = px } id acc)
            acc choices
          else acc
      | _ -> acc)
    c c

let rec loop c1 =
        let c2 = process_blocks c1 in
        let () = Printf.printf "JOINS\n" in
        let c2 = process_joins c2 in
        if CoordMap.equal (fun x y -> x = y) c1 c2 then c1 else loop c2

let circuitboard = loop circuitboard

let () = print circuitboard

let cost c =
        CoordMap.fold (fun k v acc ->
                acc + (k.y + 1 + k.x * 1000) *
                match v with
                | '|' -> 2
                | '-' -> 3
                | 'F' -> 5
                | '7' -> 7
                | 'L' -> 11
                | 'J' -> 13
                | _ -> 0) c 0

let part1 = cost circuitboard
let () = Printf.printf "part 1 = %i\n" part1
