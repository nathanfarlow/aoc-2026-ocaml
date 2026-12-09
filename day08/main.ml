open! Core
open! Common

let part1 (seed, start, length) =
  print_s [%message (length : int)];
  let seq =
    let rec aux l n size =
      if size > start + length
      then []
      else (
        let to_append, rest = List.split_n l n in
        let to_append = List.rev to_append in
        let new_l = List.tl_exn l @ to_append in
        to_append @ aux new_l (n + 1) (size + List.length to_append))
    in
    let seed = String.to_list seed in
    seed @ aux seed 1 0 |> Fn.flip List.drop (start - 1) |> Fn.flip List.take length
  in
  let result = seq |> String.of_char_list in
  print_s [%message (result : string)];
  seq |> ignore
;;

let part2 _ = failwith ""

let parse =
  let open Angstrom in
  (let%bind seed = string "Seed: " *> take_till (Char.equal '\n') in
   let%bind start = string "\nPassword start: " *> integer in
   let%map length = string "\nPassword length: " *> integer in
   seed, start, length)
  |> exec_exn
;;

let () = run_with_input_file ~part1 ~part2 ~parse
