open! Core
open! Common

let is_correct line prefix =
  let open Sequence in
  let assignments = Hashtbl.create (module Int) in
  mapi prefix ~f:Tuple2.create
  |> repeat
  |> concat
  |> zip line (* ha! *)
  |> for_all ~f:(function
    | '?', _ -> true
    | a, (i, '?') ->
      let b = Hashtbl.find_or_add assignments i ~default:(Fn.const a) in
      Char.equal a b
    | a, (_, b) -> Char.equal a b)
;;

let part1 =
  sum ~f:(fun line ->
    prefixes line
    |> Sequence.findi ~f:(fun _ prefix -> is_correct line prefix)
    |> Option.value_exn
    |> fst
    |> ( + ) 1)
  >> print_int
;;

let part2 = Sequence.(of_list >> concat) >> List.singleton >> part1
let parse = String.split_lines >> List.map ~f:String.to_sequence
let () = run_with_input_file ~part1 ~part2 ~parse
