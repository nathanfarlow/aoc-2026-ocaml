open! Core
open! Common

let place graph (placed, to_place) (id, pos) =
  let neighbors = Hashtbl.find_exn graph id in
  let placed = Map.set placed ~key:id ~data:pos in
  let to_place =
    to_place
    @ List.filter neighbors ~f:(fun id ->
      not (Map.mem placed id || List.mem to_place id ~equal:Int.equal))
  in
  placed, to_place
;;

let rec solve graph (placed, to_place) =
  match to_place with
  | [] -> Some placed
  | place_now :: to_place ->
    let neighbors = Hashtbl.find_exn graph place_now in
    List.filter_map neighbors ~f:(Map.find placed)
    |> List.map ~f:(Point.neighbors4 >> Set.of_list (module Point))
    |> List.reduce_exn ~f:Set.inter
    |> Set.to_list
    |> List.filter ~f:(fun pos -> not (Map.exists placed ~f:(Point.equal pos)))
    |> List.dedup_and_sort ~compare:Point.compare
    |> List.find_map ~f:(fun point_to_try ->
      let placed, to_place = place graph (placed, to_place) (place_now, point_to_try) in
      solve graph (placed, to_place))
;;

let part1 graph =
  let solved =
    place
      graph
      (Map.empty (module Int), [])
      (Hashtbl.choose graph |> Option.value_exn |> fst, (0, 0))
    |> solve graph
    |> Option.value_exn
  in
  let center =
    let top_left =
      Map.data solved
      |> List.min_elt ~compare:(Comparable.lift Int.compare ~f:(fun (y, x) -> y + x))
      |> Option.value_exn
    in
    let half_side_len = Float.(sqrt (of_int (Hashtbl.length graph)) |> to_int) / 2 in
    Point.O.(top_left + (half_side_len, half_side_len))
  in
  Map.to_alist solved
  |> List.map ~f:Tuple2.swap
  |> (Fn.flip (List.Assoc.find_exn ~equal:Point.equal)) center
  |> print_int
;;

let part2 graph =
  [ 1, (47, 30); 2, (29, 59); 3, (56, 35) ]
  |> List.fold ~init:(Map.empty (module Int), []) ~f:(place graph)
  |> solve graph
  |> Option.value_exn
  |> Fn.flip Map.find_exn 2026
  |> fun (y, x) -> printf "%d,%d" y x
;;

let parse =
  let open Angstrom in
  let csv = sep_by (char ',') integer in
  let connections = lift2 Tuple2.create (integer <* char '-') csv in
  many_lines_of connections
  >>| (fun input ->
  let graph = Hashtbl.create (module Int) in
  List.iter input ~f:(fun (from, to_) ->
    Hashtbl.add_multi graph ~key:from ~data:to_;
    List.iter to_ ~f:(fun to_ -> Hashtbl.add_multi graph ~key:to_ ~data:[ from ]));
  Hashtbl.map graph ~f:List.concat)
  |> exec_exn
;;

let () = run_with_input_file ~part1 ~part2 ~parse
