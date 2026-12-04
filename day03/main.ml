open! Core
open! Common

let is_square grid ((dy, dx) as dir) point =
  Point.O.[ point; point + dir; point + dir + (dx, -dy); point + (dx, -dy) ]
  |> List.for_all ~f:(Grid.get_opt grid >> Option.value ~default:false)
;;

let count_squares grid dir = Grid.count grid ~f:(fun point _ -> is_square grid dir point)

let part1 grid =
  Sequence.range 1 (max (Grid.height grid) (Grid.width grid))
  |> Sequence.sum (module Int) ~f:(fun i -> count_squares grid (0, i))
  |> print_int
;;

let part2 grid =
  Sequence.range 0 (Grid.height grid)
  |> Sequence.cartesian_product (Sequence.range 1 (Grid.width grid))
  |> Sequence.sum (module Int) ~f:(count_squares grid)
  |> print_int
;;

let parse =
  let open Angstrom in
  let cell = char '.' *> return false <|> char '#' *> return true in
  many_lines_of (many cell) |> exec_exn >> Grid.create
;;

let () = run_with_input_file ~part1 ~part2 ~parse
