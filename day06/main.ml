open! Core
open! Common

let part1 input =
  let graph =
    let graph = Hashtbl.create (module Int) in
    List.iter input ~f:(fun (from, to_) ->
      Hashtbl.add_multi graph ~key:from ~data:to_;
      List.iter to_ ~f:(fun to_ -> Hashtbl.add_multi graph ~key:to_ ~data:[ from ]));
    Hashtbl.map graph ~f:List.concat
  in
  let grid = Hashtbl.create (module Int) in
  let rec fill to_place =
    match to_place with
    | [] -> true
    | place_now :: to_place ->
      let neighbors = Hashtbl.find_exn graph place_now in
      List.filter_map neighbors ~f:(Hashtbl.find grid)
      |> List.map ~f:(Point.neighbors4 >> Set.of_list (module Point))
      |> List.reduce_exn ~f:Set.inter
      |> Set.to_list
      |> List.filter ~f:(fun pos -> not (Hashtbl.exists grid ~f:(Point.equal pos)))
      |> List.dedup_and_sort ~compare:Point.compare
      |> List.exists ~f:(fun point_to_try ->
        Hashtbl.set grid ~key:place_now ~data:point_to_try;
        let newly_need_to_place =
          List.filter neighbors ~f:(fun neighbor_id ->
            not
              (Hashtbl.mem grid neighbor_id
               || List.mem to_place neighbor_id ~equal:Int.equal))
        in
        match fill (to_place @ newly_need_to_place) with
        | true -> true
        | false ->
          Hashtbl.remove grid place_now;
          false)
  in
  let x, neighbors = Hashtbl.to_alist graph |> List.hd_exn in
  Hashtbl.set grid ~key:x ~data:(0, 0);
  let _ = fill neighbors in
  let min f =
    Hashtbl.data grid
    |> List.map ~f
    |> List.min_elt ~compare:Int.compare
    |> Option.value_exn
  in
  let min_x = min snd in
  let max_x = min (snd >> Int.neg) |> Int.neg in
  let min_y = min fst in
  let max_y = min (fst >> Int.neg) |> Int.neg in
  print_s [%message (min_x : int)];
  print_s [%message (max_x : int)];
  print_s [%message (min_y : int)];
  print_s [%message (max_y : int)];
  let h = max_y - min_y in
  let w = max_x - min_x in
  (* print_s [%message (g : int Grid.t)]; *)
  let grid = Hashtbl.map grid ~f:(fun p -> Point.O.(p - (min_y, min_x))) in
  (* print_s [%message (grid : (int, Point.t) Hashtbl.t)]; *)
  Hashtbl.to_alist grid
  |> List.find_exn ~f:(fun (_, p) -> Point.equal p (h / 2, w / 2))
  |> fst
  |> print_int;
  (* let _g = *)
  (*   Grid.init ~h ~w ~f:(fun point -> *)
  (*     Hashtbl.to_alist grid *)
  (*     |> List.find_map_exn ~f:(fun (k, p) -> *)
  (*       if Point.O.(Point.equal p point) then Some k else None)) *)
  (* in *)
  (* print_s [%message (_g : int Grid.t)]; *)
  ()
;;

let part2 _input = failwith ""

let parse =
  let open Angstrom in
  let csv = sep_by (char ',') integer in
  let connections = lift2 Tuple2.create (integer <* char '-') csv in
  many_lines_of connections |> exec_exn
;;

let () = run_with_input_file ~part1 ~part2 ~parse
