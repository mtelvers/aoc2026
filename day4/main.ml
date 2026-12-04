let input =
  In_channel.with_open_text Sys.argv.(1) @@ fun ic -> In_channel.input_lines ic

let bcompare s t =
  let rec loop n =
    if n < 0 then true
    else if String.get s n = String.get t n || String.get s n = '?' then
      loop (n - 1)
    else false
  in
  loop (String.length s - 1)

let rec get s m n i =
  if (m * n) + i < String.length s then
    let ch = String.get s ((m * n) + i) in
    if ch = '?' then get s (m + 1) n i else ch
  else '?'

let rec loop barcode n =
  let sub = String.sub barcode 0 n in
  let len = String.length barcode in
  let sub =
    String.mapi
      (fun i ch -> if ch = '?' && n + i < len then get barcode 1 n i else ch)
      sub
  in
  let full =
    List.init ((len / String.length sub) + 1) (fun _ -> sub) |> String.concat ""
  in
  let r = bcompare barcode full in
  if r then n else loop barcode (n + 1)

let part1 = List.fold_left (fun acc barcode -> acc + loop barcode 1) 0 input
let () = Printf.printf "part 1: %i\n" part1
let part2 = loop (String.concat "" input) 1
let () = Printf.printf "part 2: %i\n" part2
