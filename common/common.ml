open! Core
module Math = Math
module Grid = Grid
module Point = Point

module Syntax = struct
  include Option.Let_syntax

  let ( >> ) f g x = g (f x)
end

include Syntax

module Angstrom = struct
  include Angstrom
  include Angstrom.Let_syntax

  let skip_space =
    skip_while (function
      | ' ' | '\t' -> true
      | _ -> false)
  ;;

  let integer =
    let%bind prefix = string "-" <|> string "+" <|> return "" in
    let%map digits = take_while1 Char.is_digit in
    Int.of_string (prefix ^ digits)
  ;;

  let skip_space_or_line = skip_while Char.is_whitespace

  let many_lines_of ?(trim = true) p =
    let p = if trim then skip_space *> p <* skip_space else p in
    sep_by end_of_line p <* (end_of_line <|> return ())
  ;;

  let exec_exn ?(trim = true) ?(consume = Angstrom.Consume.All) parser s =
    let s = if trim then String.strip s else s in
    parse_string ~consume parser s |> Result.ok_or_failwith
  ;;

  let exec_opt ?trim ?consume parser s =
    match exec_exn ?trim ?consume parser s with
    | x -> Some x
    | exception _ -> None
  ;;

  let take_till_p p =
    let aux =
      fix (fun aux ->
        let yes_p = p >>| fun p_res -> [], p_res in
        let no_p =
          let%bind char = any_char in
          let%map chars, p_res = aux in
          char :: chars, p_res
        in
        yes_p <|> no_p)
    in
    aux >>| Tuple2.map_fst ~f:String.of_list
  ;;

  let skip_till_p p = take_till_p p >>| snd
  let take_till_p p = take_till_p p >>| fst
  let digit = satisfy Char.is_digit >>| Char.to_string >>| Int.of_string
end

let zip_next l =
  let rec aux acc = function
    | [] | [ _ ] -> acc
    | x :: (y :: _ as xs) -> aux ((x, y) :: acc) xs
  in
  aux [] l |> List.rev
;;

let%expect_test "zip_next" =
  zip_next [ 1; 2; 3; 4 ] |> [%sexp_of: (int * int) list] |> print_s;
  [%expect {| ((1 2) (2 3) (3 4)) |}];
  zip_next [ 1; 2 ] |> [%sexp_of: (int * int) list] |> print_s;
  [%expect {| ((1 2)) |}];
  zip_next [ 1 ] |> [%sexp_of: (int * int) list] |> print_s;
  [%expect {| () |}];
  zip_next [] |> [%sexp_of: (int * int) list] |> print_s;
  [%expect {| () |}]
;;

let sum ~f = List.sum (module Int) ~f
let print_int = printf "%d\n"

let triangular l =
  let open Sequence.Generator in
  let rec aux = function
    | [] -> return ()
    | x :: xs -> yield (x, xs) >>= fun () -> aux xs
  in
  run (aux l)
;;

let%expect_test "triangular" =
  let print = [%sexp_of: (string * string list) Sequence.t] >> print_s in
  triangular [ "a"; "b"; "c" ] |> print;
  [%expect {| ((a (b c)) (b (c)) (c ())) |}];
  triangular [ "a"; "b" ] |> print;
  [%expect {| ((a (b)) (b ())) |}];
  triangular [ "a" ] |> print;
  [%expect {| ((a ())) |}];
  triangular [] |> print;
  [%expect {| () |}]
;;

let all_pairs l =
  Sequence.concat_map (triangular l) ~f:(fun (x, xs) ->
    Sequence.of_list (List.map xs ~f:(fun y -> x, y)))
;;

let%expect_test "all_pairs" =
  let print = [%sexp_of: (string * string) Sequence.t] >> print_s in
  all_pairs [ "a"; "b"; "c" ] |> print;
  [%expect {| ((a b) (a c) (b c)) |}];
  all_pairs [ "a"; "b" ] |> print;
  [%expect {| ((a b)) |}];
  all_pairs [ "a" ] |> print;
  [%expect {| () |}];
  all_pairs [] |> print;
  [%expect {| () |}]
;;

let prefixes l =
  let open Sequence in
  fold l ~init:(empty, empty) ~f:(fun (current_prefix, all_prefixes) x ->
    let current_prefix = append current_prefix (singleton x) in
    let all_prefixes = append all_prefixes (singleton current_prefix) in
    current_prefix, all_prefixes)
  |> snd
;;

let%expect_test "prefixes" =
  let print = [%sexp_of: string Sequence.t Sequence.t] >> print_s in
  let prefixes = Sequence.of_list >> prefixes in
  prefixes [ "a"; "b"; "c" ] |> print;
  [%expect {| ((a) (a b) (a b c)) |}];
  prefixes [ "a"; "b" ] |> print;
  [%expect {| ((a) (a b)) |}];
  prefixes [ "a" ] |> print;
  [%expect {| ((a)) |}];
  prefixes [] |> print;
  [%expect {| () |}]
;;

let rec permutations xs =
  let open Sequence in
  match is_empty xs with
  | true -> return empty
  | false ->
    concat_mapi xs ~f:(fun index x ->
      filteri xs ~f:(fun i _ -> i <> index)
      |> permutations
      |> map ~f:(append @@ singleton x))
;;

let%expect_test "permutations" =
  let test =
    Sequence.of_list >> permutations >> [%sexp_of: int Sequence.t Sequence.t] >> print_s
  in
  test [];
  [%expect {| (()) |}];
  test [ 1 ];
  [%expect {| ((1)) |}];
  test [ 1; 2 ];
  [%expect {| ((1 2) (2 1)) |}];
  test [ 1; 2; 3 ];
  [%expect {| ((1 2 3) (1 3 2) (2 1 3) (2 3 1) (3 1 2) (3 2 1)) |}]
;;

let run_with_input_file ~part1 ~part2 ~parse =
  Command.basic
    ~summary:"Advent of code"
    (let%map_open.Command f =
       choose_one
         ~if_nothing_chosen:
           (Default_to
              (fun s ->
                print_endline "Part 1:";
                part1 s;
                print_endline "Part 2:";
                part2 s))
         [ flag "--part1" no_arg ~doc:"Run part 1"
           |> map ~f:(fun b -> Option.some_if b part1)
         ; flag "--part2" no_arg ~doc:"Run part 2"
           |> map ~f:(fun b -> Option.some_if b part2)
         ]
     and input = anon ("input file" %: string) in
     fun () -> In_channel.read_all input |> parse |> f)
  |> Command_unix.run
;;
