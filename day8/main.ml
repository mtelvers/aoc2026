let seed = Sys.argv.(1)
let start = int_of_string Sys.argv.(2)
let length = int_of_string Sys.argv.(3)
let start = start - 1

let rec loop n s =
  let l = String.length s in
  if l < start + length then
    let s =
      String.init (n + l) (fun i ->
          if i < l then String.get s i else String.get s (n + n - 2 + l - i))
    in
    loop (n + 1) s
  else s

let s = loop 1 seed
let password = String.sub s start length
let () = Printf.printf "part 1: %s\n" password
let start = start + 100000000000000
let strlen n = (n * (n - 1) / 2) + String.length seed

let rec loop n min_len =
  if strlen n > min_len then n - 1 else loop (n + 1) min_len

let rec loop2 i =
  if i >= String.length seed then
    let n = loop 1 i in
    let j = i - strlen n in
    loop2 ((2 * n) - 2 - j)
  else i

let s = String.init length (fun i -> String.get seed (loop2 (start + i)))
let () = Printf.printf "part2 %s\n" s
