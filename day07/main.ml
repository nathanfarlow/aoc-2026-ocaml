open! Core
open! Common

type desc =
  | Absolute of Point.t
  | Relative of
      { from : string
      ; offset : Point.t
      }
  | Between of string * string
[@@deriving sexp_of, variants]

let part1 (input : (string, desc list) Hashtbl.t) =
  let rec compute_position = function
    | Absolute point -> Some point
    | Relative { from; offset } ->
      let%map from = Hashtbl.find_exn input from |> List.find_map ~f:compute_position in
      Point.O.(offset + from)
    | Between (a, b) ->
      let%bind ay, ax = Hashtbl.find_exn input a |> List.find_map ~f:compute_position in
      let%map by, bx = Hashtbl.find_exn input b |> List.find_map ~f:compute_position in
      (ay + by) / 2, (ax + bx) / 2
  in
  let shovel = Hashtbl.find_exn input "SHOVEL" |> List.hd_exn in
  let pos = compute_position shovel |> Option.value_exn in
  print_s [%message (pos : Point.t)];
  ()
;;

let part2 _ = ()

let parse =
  let open Angstrom in
  let point = lift2 Tuple2.create (integer <* char ',') integer in
  let absolute = string " is at " *> point >>| absolute in
  let relative =
    let%bind offset = string " is " *> point <* string " from " in
    let%map from = take_while Char.is_alpha in
    relative ~from ~offset
  in
  let between =
    lift2
      between
      (string " is between " *> take_till_p (string " and "))
      (take_while Char.is_alpha)
  in
  lift2 Tuple2.create (take_till (Char.equal ' ')) (absolute <|> relative <|> between)
  |> many_lines_of
  |> exec_exn
  >> Hashtbl.of_alist_multi (module String)
;;

let () = run_with_input_file ~part1 ~part2 ~parse
