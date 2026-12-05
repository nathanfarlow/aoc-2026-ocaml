open! Core
open! Common

type instruction =
  | Id
  | Append of int
  | Multiply of int
  | Divide of int
  | Replace of (int * int)
  | Octal
  | Backspace
[@@deriving sexp_of, variants]

let apply instruction value =
  match instruction with
  | Id -> value
  | Append x -> Int.(of_string (to_string value ^ to_string x))
  | Multiply x -> value * x
  | Divide x -> value / x
  | Replace (from, to_) ->
    let value = Int.to_string value in
    let from = Int.to_string from in
    let to_ = Int.to_string to_ in
    String.substr_replace_all value ~pattern:from ~with_:to_ |> Int.of_string
  | Octal -> sprintf "%o" value |> Int.of_string
  | Backspace -> value / 10
;;

let part1 input =
  (* print_s [%message (input : instruction list)]; *)
  let input = Sequence.of_list (Id :: input) in
  let combos = Sequence.(cartesian_product input input |> cartesian_product input) in
  let all = Hash_set.create (module Int) in
  Sequence.iter combos ~f:(fun (a, (b, c)) ->
    let v = apply a 0 |> apply b |> apply c in
    Hash_set.add all v);
  Hash_set.sum (module Int) all ~f:Fn.id |> print_int
;;

let part2 _ = failwith ""

let parse =
  let open Angstrom in
  let in_brackets f = char '[' *> f <* char ']' in
  let append = in_brackets integer >>| append in
  let multiply = in_brackets (char '*' *> integer) >>| multiply in
  let divide = in_brackets (char '/' *> integer) >>| divide in
  let replace =
    let inside = lift2 Tuple2.create (integer <* string "->") integer in
    in_brackets inside >>| replace
  in
  let octal = string "[oct]" *> return octal in
  let backspace = string "[bksp]" *> return backspace in
  [ append; multiply; divide; replace; octal; backspace ]
  |> List.reduce_exn ~f:( <|> )
  |> sep_by space
  |> exec_exn
;;

let () = run_with_input_file ~part1 ~part2 ~parse
