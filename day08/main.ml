open! Core
open! Common

let rec find seed i =
  match List.nth seed i with
  | Some c -> c
  | None ->
    let i = i - List.length seed in
    let pos = (sqrt (Float.of_int ((8 * i) + 1)) -. 1.) /. 2. |> Float.to_int in
    let offset = i - (pos * (pos + 1) / 2) in
    find seed ((2 * pos) - offset)
;;

let part1 (seed, start, length) =
  List.range (start - 1) (start + length - 1)
  |> List.map ~f:(find seed)
  |> List.iter ~f:(printf "%c");
  print_endline ""
;;

let part2 (seed, start, length) = part1 (seed, start + 100000000000000, length)

let parse =
  let open Angstrom in
  (let%bind seed = string "Seed: " *> take_till (Char.equal '\n') in
   let%bind start = string "\nPassword start: " *> integer in
   let%map length = string "\nPassword length: " *> integer in
   String.to_list seed, start, length)
  |> exec_exn
;;

let () = run_with_input_file ~part1 ~part2 ~parse
