open! Core
open! Common

let part1 =
  let seq =
    String.to_list "roygbv" |> Sequence.cycle_list_exn |> Sequence.mapi ~f:Tuple2.create
  in
  List.fold ~init:seq ~f:(fun seq command ->
    Sequence.drop seq 1 |> Sequence.drop_while ~f:(snd >> Char.( <> ) command))
  >> Sequence.hd_exn
  >> fst
  >> print_int
;;

let part2 =
  List.sort ~compare:(Comparable.lift Int.compare ~f:(String.index_exn "rvbgyo")) >> part1
;;

let parse = String.strip >> String.to_list
let () = run_with_input_file ~part1 ~part2 ~parse
