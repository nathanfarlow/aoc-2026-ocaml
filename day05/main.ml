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
[@@deriving variants]

let apply instruction value =
  let lift3 a b c f = Int.(of_string (f (to_string a) (to_string b) (to_string c))) in
  match instruction with
  | Id -> value
  | Append x -> lift3 value x 0 (fun value x _ -> value ^ x)
  | Multiply x -> value * x
  | Divide x -> value / x
  | Replace (from, to_) ->
    lift3 value from to_ (fun value pattern with_ ->
      String.substr_replace_all value ~pattern ~with_)
  | Octal -> sprintf "%o" value |> Int.of_string
  | Backspace -> value / 10
;;

let with_set f =
  let set = Hash_set.create (module Int) in
  f set;
  Hash_set.sum (module Int) set ~f:Fn.id |> print_int
;;

let part1 input =
  let input = Sequence.of_list input in
  let combos = Sequence.(cartesian_product input input |> cartesian_product input) in
  with_set (fun all ->
    Sequence.iter combos ~f:(fun (a, (b, c)) ->
      apply a 0 |> apply b |> apply c |> Hash_set.add all))
;;

let part2 input =
  with_set (fun all ->
    let rec dfs value =
      if not (Hash_set.mem all value)
      then (
        Hash_set.add all value;
        List.iter input ~f:(fun instruction ->
          let value = apply instruction value in
          if value < 10000 then dfs value))
    in
    dfs 0)
;;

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
  >>| List.cons Id
  |> exec_exn
;;

let () = run_with_input_file ~part1 ~part2 ~parse
