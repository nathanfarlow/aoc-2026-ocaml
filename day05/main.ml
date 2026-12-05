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

let part2 input =
  let choices = Id :: input in
  let all = Hash_set.create (module Int) in
  let rec dfs value =
    match Hash_set.mem all value with
    | true -> ()
    | false ->
      Hash_set.add all value;
      List.iter choices ~f:(fun instruction ->
        match apply instruction value with
        | value when value < 10000 -> dfs value
        | _ -> ())
  in
  dfs 0;
  Hash_set.sum (module Int) all ~f:Fn.id |> print_int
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
  |> exec_exn
;;

let () = run_with_input_file ~part1 ~part2 ~parse
