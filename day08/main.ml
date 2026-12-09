open! Core
open! Common

(* abcde *)

(* a cb edc caed ebcae cdebca accdebc deaccdeb *)

let part1 (seed, start, length) =
  let seed = String.to_list seed in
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
    aux seed 1 0
  in
  List.filter_mapi seq ~f:(fun i v -> if Char.equal v 'a' then Some i else None)
  |> List.iter ~f:print_int;
  seed @ seq
  |> Fn.flip List.drop (start - 1)
  |> Fn.flip List.take length
  |> String.of_char_list
  |> print_endline
;;

let rec find seed i =
  print_s [%message "calling" (i : int)];
  match List.nth seed i with
  | Some c -> c
  | None ->
    (* 6 = 2 *)
    (* a cb edc caed ebcae cdebca accdebc deaccdeb *)
    let base = List.length seed in
    print_s [%message (base : int)];
    let i = i - base in
    print_s [%message (i : int)];
    let pos = (sqrt (Float.of_int ((8 * i) + 1)) -. 1.) /. 2. |> Float.to_int in
    print_s [%message (pos : int)];
    let offset = i - (pos * (pos + 1) / 2) in
    print_s [%message (offset : int)];
    let width = pos + 1 in
    print_s [%message (width : int)];
    find seed (pos + width - offset - 1)
;;

(* print_s [%message (pos : int)]; *)
(* print_s [%message (offset : int)]; *)
(* print_s [%message (width : int)]; *)
(* failwith "" *)

(* abcde acbedccaedebcaecdebcaaccdebcdeaccdebbedeaccdeacbedeaccdceacbedeacc *)

let part2 (seed, start, length) =
  let seed = String.to_list seed in
  let start = start + 100000000000000 - 1 in
  List.range start (start + length)
  |> List.map ~f:(find seed)
  |> List.iter ~f:(printf "%c");
  print_endline ""
;;

let parse =
  let open Angstrom in
  (let%bind seed = string "Seed: " *> take_till (Char.equal '\n') in
   let%bind start = string "\nPassword start: " *> integer in
   let%map length = string "\nPassword length: " *> integer in
   seed, start, length)
  |> exec_exn
;;

let () = run_with_input_file ~part1 ~part2 ~parse
