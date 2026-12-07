let input =
  In_channel.with_open_text Sys.argv.(1) @@ fun ic -> In_channel.input_lines ic

let input = List.map (fun s -> String.split_on_char ' ' s) input
let ( ++ ) (x1, y1) (x2, y2) = (x1 + x2, y1 + y2)
let ( // ) (x1, y1) n = (x1 / n, y1 / n)

let pair_of_string s =
  match String.split_on_char ',' s with
  | x :: y :: _ -> (int_of_string x, int_of_string y)
  | _ -> (0, 0)

let rec process v =
  let l = List.find (fun lst -> List.hd lst = v) input in
  match l with
  | _ :: "is" :: "between" :: v1 :: "and" :: v2 :: _ ->
      (process v1 ++ process v2) // 2
  | _ :: "is" :: "at" :: coord :: _ -> pair_of_string coord
  | _ :: "is" :: coord :: "from" :: v :: _ -> process v ++ pair_of_string coord
  | _ -> (0, 0)

let x, y = process "SHOVEL"
let () = Printf.printf "part 1: %i %i\n" x y

let vars =
  List.map
    (fun l ->
      match l with
      | v1 :: "is" :: "between" :: v2 :: "and" :: v3 :: _ -> [ v1; v2; v3 ]
      | v1 :: "is" :: "at" :: _ -> [ v1 ]
      | v1 :: "is" :: _ :: "from" :: v2 :: _ -> [ v1; v2 ]
      | _ -> [])
    input
  |> List.flatten |> List.sort_uniq compare

let nvars = List.length vars
let nequations = List.length input
let () = Printf.printf "%i vars\n" nvars
let indicies = List.combine vars (List.init nvars (fun i -> i))
let matrix = Array.make_matrix nequations (nvars + 2) 0.

let pair_of_string s =
  match String.split_on_char ',' s with
  | x :: y :: _ -> (float_of_string x, float_of_string y)
  | _ -> (0., 0.)

let () =
  List.iteri
    (fun i l ->
      match l with
      | v1 :: "is" :: "between" :: v2 :: "and" :: v3 :: _ ->
          matrix.(i).(List.assoc v1 indicies) <- 2.;
          matrix.(i).(List.assoc v2 indicies) <- -1.;
          matrix.(i).(List.assoc v3 indicies) <- -1.;
          matrix.(i).(nvars) <- 0.;
          matrix.(i).(nvars + 1) <- 0.
      | v1 :: "is" :: "at" :: coord :: _ ->
          matrix.(i).(List.assoc v1 indicies) <- 1.;
          let c = pair_of_string coord in
          matrix.(i).(nvars) <- fst c;
          matrix.(i).(nvars + 1) <- snd c
      | v1 :: "is" :: coord :: "from" :: v2 :: _ ->
          matrix.(i).(List.assoc v1 indicies) <- 1.;
          matrix.(i).(List.assoc v2 indicies) <- -1.;
          let c = pair_of_string coord in
          matrix.(i).(nvars) <- fst c;
          matrix.(i).(nvars + 1) <- snd c
      | _ -> ())
    input

let pivot_of = Array.make nvars (-1)

let () =
  let r = ref 0 in
  for c = 0 to nvars - 1 do
    let rec find p =
      if p >= List.length input then None
      else if matrix.(p).(c) <> 0. then Some p
      else find (p + 1)
    in
    match find !r with
    | None -> ()
    | Some p ->
        let tmp = matrix.(p) in
        matrix.(p) <- matrix.(!r);
        matrix.(!r) <- tmp;
        let pv = matrix.(!r).(c) in
        matrix.(!r) <- Array.map (fun v -> v /. pv) matrix.(!r);
        Array.iteri
          (fun i row ->
            let f = row.(c) in
            if i <> !r && f <> 0. then
              matrix.(i) <-
                Array.mapi (fun j v -> v -. (f *. matrix.(!r).(j))) row)
          matrix;
        pivot_of.(c) <- !r;
        incr r
  done

let () =
  match List.assoc_opt "X" indicies with
  | None -> ()
  | Some xi ->
      let row = matrix.(pivot_of.(xi)) in
      Printf.printf "part 2 = %.0f,%.0f\n" row.(nvars) row.(nvars + 1)
