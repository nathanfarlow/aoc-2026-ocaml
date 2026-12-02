open! Core
open! Common

let go compare =
  List.sort_and_group ~compare:Int.compare
  >> List.sort ~compare
  >> Fn.flip List.take 3
  >> List.map ~f:List.hd_exn
  >> List.reduce_exn ~f:( * )
  >> print_int
;;

let compare = Comparable.lift ~f:List.length Int.compare
let part1 = go (compare |> Comparable.reverse)
let part2 = go compare

let parse =
  let open Angstrom in
  many_lines_of integer |> exec_exn
;;

let () = run_with_input_file ~part1 ~part2 ~parse
