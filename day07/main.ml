open! Core
open! Common

(* let () = *)
(*   let open Z3 in *)
(*   let open Z3.Expr in *)
(*   let open Z3.Solver in *)
(*   let open Z3.Arithmetic in *)
(*   let open Z3.Arithmetic.Integer in *)
(*   let open Z3.Boolean in *)
(*   let ctx = mk_context [ "model", "true"; "proof", "false" ] in *)
(*   let a = Expr.mk_const ctx (Symbol.mk_string ctx "a") (Integer.mk_sort ctx) in *)
(*   let b = Expr.mk_const ctx (Symbol.mk_string ctx "b") (Integer.mk_sort ctx) in *)
(*   let c = Expr.mk_const ctx (Symbol.mk_string ctx "c") (Integer.mk_sort ctx) in *)
(*   let solver = mk_solver ctx None in *)
(*   let add = mk_add ctx [ a; b ] in *)
(*   Solver.add solver [ mk_eq ctx a b; mk_eq ctx add c; mk_eq ctx c (mk_numeral_i ctx 4) ]; *)
(*   let _ = check solver [] in *)
(*   let _k = *)
(*     let model = get_model solver |> Option.value_exn in *)
(*     Model.eval model a true *)
(*     |> Option.value_exn *)
(*     |> Arithmetic.Integer.get_big_int *)
(*     |> Z.to_int *)
(*     |> print_int *)
(*   in *)
(*   failwith "bruh" *)
(* ;; *)

type desc =
  | Absolute of Point.t
  | Relative of
      { from : string
      ; offset : Point.t
      }
  | Between of string * string
[@@deriving sexp_of, variants]

let go (input : (string * desc) list) =
  let open Z3 in
  let open Z3.Expr in
  let open Z3.Solver in
  let open Z3.Arithmetic in
  let open Z3.Arithmetic.Real in
  let open Z3.Boolean in
  let ctx = mk_context [] in
  let solver = mk_solver ctx None in
  let sort = Real.mk_sort ctx in
  let var name =
    let one name = Expr.mk_const ctx (Symbol.mk_string ctx name) sort in
    one (name ^ "_y"), one (name ^ "_x")
  in
  let eq = mk_eq ctx in
  let const = mk_numeral_i ctx in
  List.iter input ~f:(fun (id, fact) ->
    let id_y, id_x = var id in
    match fact with
    | Absolute (y, x) -> add solver [ eq id_y (const y); eq id_x (const x) ]
    | Relative { from; offset = o_y, o_x } ->
      let o_y, o_x = const o_y, const o_x in
      let from_y, from_x = var from in
      add
        solver
        [ eq id_y (mk_add ctx [ from_y; o_y ]); eq id_x (mk_add ctx [ from_x; o_x ]) ]
    | Between (a, b) ->
      let a_y, a_x = var a in
      let b_y, b_x = var b in
      let p_y = mk_div ctx (mk_add ctx [ b_y; a_y ]) (const 2) in
      let p_x = mk_div ctx (mk_add ctx [ b_x; a_x ]) (const 2) in
      add solver [ eq p_y id_y; eq p_x id_x ]);
  let status = check solver [] in
  Solver.string_of_status status |> print_endline;
  let var_y, var_x = var "X" in
  let model = get_model solver |> Option.value_exn in
  Model.eval model var_x false
  |> Option.value_exn
  |> Real.get_ratio
  |> Q.to_int
  |> print_int
;;

(* let part1 (input : (string, desc list) Hashtbl.t) = *)
(*   let rec compute_position = function *)
(*     | Absolute point -> Some point *)
(*     | Relative { from; offset } -> *)
(*       let%map from = Hashtbl.find_exn input from |> List.find_map ~f:compute_position in *)
(*       Point.O.(offset + from) *)
(*     | Between (a, b) -> *)
(*       let%bind ay, ax = Hashtbl.find_exn input a |> List.find_map ~f:compute_position in *)
(*       let%map by, bx = Hashtbl.find_exn input b |> List.find_map ~f:compute_position in *)
(*       (ay + by) / 2, (ax + bx) / 2 *)
(*   in *)
(*   let shovel = Hashtbl.find_exn input "SHOVEL" |> List.hd_exn in *)
(*   let pos = compute_position shovel |> Option.value_exn in *)
(*   print_s [%message (pos : Point.t)]; *)
(*   () *)
(* ;; *)

let part1 _ = failwith ""

let part2 (input : (string * desc) list) =
  let assignments = Hashtbl.create (module String) in
  (* let facts = *)
  (*   Hashtbl.to_alist input *)
  (*   |> List.concat_map ~f:(fun (id, facts) -> List.map facts ~f:(fun fact -> id, fact)) *)
  (* in *)
  let deduce (id, desc) =
    let len = Hashtbl.length assignments in
    print_s [%message (len : int)];
    let find = Hashtbl.find assignments in
    match desc with
    | Absolute point -> Some (id, point)
    | Relative { from; offset } ->
      (match find id, find from with
       | Some idp, None -> Some (from, Point.O.(offset - idp)) (* TODO: think more *)
       | None, Some fromp -> Some (id, Point.O.(fromp + offset))
       | _ -> None)
    | Between (a, b) ->
      (match find a, find id, find b with
       | Some ap, None, Some bp -> Some (id, Point.O.((ap + bp) / (2, 2)))
       | None, Some mp, Some bp -> Some (a, Point.O.(mp + (mp - bp)))
       | Some ap, Some mp, None -> Some (b, Point.O.(mp + (mp - ap)))
       | _ -> None)
  in
  for _ = 0 to List.length input do
    List.iter
      input
      ~f:
        (deduce
         >> Option.iter ~f:(fun (id, desc) -> Hashtbl.set assignments ~key:id ~data:desc)
        )
  done;
  let shovel = Hashtbl.find_exn assignments "H" in
  print_s [%message (shovel : Point.t)];
  ()
;;

(*   let part2 (input : (string, desc list) Hashtbl.t) = *)
(*   let input = *)
(*     Hashtbl.to_alist input *)
(*     |> List.concat_map ~f:(fun (id, facts) -> *)
(*       let new_facts = *)
(*         List.concat_map facts ~f:(function *)
(*           | Absolute point -> [] *)
(*           | Relative { from; offset } -> *)
(*             [ from, [ relative ~from:id ~offset:Point.O.((-1, -1) * offset) ] ] *)
(*           | Between (a, b) -> *)
(*             [ a, [ endpoint ~middle:id ~other_end:b ] *)
(*             ; b, [ endpoint ~middle:id ~other_end:a ] *)
(*             ] *)
(*           | _ -> assert false) *)
(*       in *)
(*       (id, facts) :: new_facts) *)
(*     |> Hashtbl.of_alist_multi (module String) *)
(*     |> Hashtbl.map ~f:List.concat *)
(*   in *)
(*   let rec compute_position seen id = *)
(*     (\* print_s [%message "searching for" (id : string)]; *\) *)
(*     match Set.mem seen id with *)
(*     | true -> None *)
(*     | false -> *)
(*       let seen = Set.add seen id in *)
(*       Hashtbl.find_exn input id *)
(*       |> List.find_map ~f:(fun fact -> *)
(*         (\* print_s [%message (fact : desc)]; *\) *)
(*         match fact with *)
(*         | Absolute point -> Some point *)
(*         | Relative { from; offset } -> *)
(*           let%map from = compute_position seen from in *)
(*           Point.O.(offset + from) *)
(*         | Between (a, b) -> *)
(*           let%bind ay, ax = compute_position seen a in *)
(*           let%map by, bx = compute_position seen b in *)
(*           (ay + by) / 2, (ax + bx) / 2 *)
(*         | Endpoint { middle; other_end } -> *)
(*           let%bind middle = compute_position seen middle in *)
(*           let%map other_end = compute_position seen other_end in *)
(*           Point.O.(middle + (middle - other_end))) *)
(*   in *)
(*   let _all = *)
(*     Hashtbl.iter_keys input ~f:(fun key -> *)
(*       let pos = compute_position (Set.empty (module String)) key in *)
(*       match pos with *)
(*       | None -> print_s [%message "Could not find for " (key : string)] *)
(*       | Some _ -> ()) *)
(*   in *)
(*   let shovel = compute_position (Set.empty (module String)) "X" in *)
(*   print_s [%message (shovel : Point.t option)]; *)
(*   (\* let shovel = Hashtbl.find_exn input "KBH" |> List.hd_exn in *\) *)
(*   (\* (\\* let pos = compute_position (Set.empty shovel |> Option.value_exn in *\\) *\) *)
(*   (\* print_s [%message (pos : Point.t)]; *\) *)
(*   () *)
(* ;; *)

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
;;

let () = run_with_input_file ~part1 ~part2:go ~parse
