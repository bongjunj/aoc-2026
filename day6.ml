type conn = int * int list

type point =
  | Corner of int * int
  | Side of int * int * int
  | Cross of int * int * int * int

module IntSet = Set.Make (Int)
module IntMap = Map.Make (Int)

(* 7-8; 6-9,8; 1-4,6; ... *)
let parse_line str =
  match String.split_on_char '-' str with
  | [ src; dests ] ->
      let src = int_of_string src in
      let dests = String.split_on_char ',' dests |> List.map int_of_string in
      (src, dests)
  | _ -> failwith "invalid input"

let add u v g =
  let add_directional u v g =
    g
    |> IntMap.update u (function
      | None -> Some (IntSet.singleton v)
      | Some s -> Some (IntSet.add v s))
  in
  g |> add_directional u v |> add_directional v u

let parse_file filename =
  let lines = In_channel.with_open_text filename In_channel.input_lines in
  List.map parse_line lines
  |> List.fold_left
       (fun g (src, dests) ->
         let dirs = dests |> List.map (fun dst -> (src, dst)) in
         List.fold_left (fun g (src, dst) -> add src dst g) g dirs)
       IntMap.empty
  |> IntMap.map (fun dests ->
      match IntSet.elements dests with
      | [ x1; x2 ] -> Corner (x1, x2)
      | [ x1; x2; x3 ] -> Side (x1, x2, x3)
      | [ x1; x2; x3; x4 ] -> Cross (x1, x2, x3, x4)
      | _ -> failwith "Invalid point")

(* let conn_to_string (src, dests) = *)
(*   let pp_sep fmt () = Format.fprintf fmt "; " in *)
(*   Format.asprintf "%n -> [%a]" src *)
(*     (Format.pp_print_list ~pp_sep Format.pp_print_list) *)
(*     dests *)

let pp_point fmt p =
  match p with
  | Corner (x1, x2) -> Format.fprintf fmt "Corner(%d, %d)" x1 x2
  | Side (x1, x2, x3) -> Format.fprintf fmt "Side(%d, %d, %d)" x1 x2 x3
  | Cross (x1, x2, x3, x4) ->
      Format.fprintf fmt "Cross(%d, %d, %d, %d)" x1 x2 x3 x4

let neighbors grid node =
  match IntMap.find node grid with
  | Corner (x1, x2) -> [ x1; x2 ]
  | Side (x1, x2, x3) -> [ x1; x2; x3 ]
  | Cross (x1, x2, x3, x4) -> [ x1; x2; x3; x4 ]

(* TODO: rewrite, easier... *)
let rec explore grid depth frontier seen =
  if depth = 0 || IntSet.is_empty frontier then seen
  else
    let next_frontier, seen =
      IntSet.fold
        (fun node (next_acc, seen_acc) ->
          List.fold_left
            (fun (n_acc, s_acc) nb ->
              if IntSet.mem nb s_acc then (n_acc, s_acc)
              else (IntSet.add nb n_acc, IntSet.add nb s_acc))
            (next_acc, seen_acc) (neighbors grid node))
        frontier (IntSet.empty, seen)
    in
    explore grid (depth - 1) next_frontier seen

(***************************************************)

(* the day6 example *)
let () =
  let points = parse_file "./input-6" in
  points
  |> IntMap.iter (fun id point -> Format.printf "%d -> %a@." id pp_point point);
  let size = IntMap.cardinal points in
  let reach = sqrt (float_of_int size) |> int_of_float in
  Format.eprintf "size = %d, reach = %d@." size reach;
  let corners =
    points
    |> IntMap.filter (fun id point ->
        match point with Corner _ -> true | _ -> false)
    |> IntMap.bindings |> List.map fst
  in
  (* corners |> List.map (fun corner_id -> explore points reach corner_id IntSet.empty) *)
  (* |> List.iter (fun set -> *)
  (*   set |> IntSet.iter (fun id -> Format.eprintf "%d, " id); *)
  (*   Format.eprintf "@."; *)
  (* ); *)
  match
    corners
    |> List.map (fun corner_id ->
        Format.eprintf "corner: %d@." corner_id;
        explore points (reach - 1) (IntSet.singleton corner_id) (IntSet.singleton corner_id))
  with
  | hd :: tl ->
      List.fold_left IntSet.inter hd tl
      |> IntSet.iter (fun it -> Format.eprintf "intersect: %d@." it)
  | _ -> failwith ""
(* let corners, sides, insides = Lighting.categorize lightings in *)
(* let max_id, count = Lighting.max_neighbors lightings in *)
(* Format.printf "%n, %n %n@." (Lighting.IntMap.cardinal lightings) max_id count *)
(* List.iter (fun conn -> Format.printf "%s@." (conn_to_string conn)) conns *)

(* let () = *)
(*   let conns = read_file "./input-6" |> List.map parse_line in *)
(*   let lightings = Lighting.of_connections conns in *)
(*   let max_id, count = Lighting.max_neighbors lightings in *)
(*   Format.printf "%n, %n %n@." (Lighting.IntMap.cardinal lightings) max_id count *)

(* the size of the grid must be 3, 5, 7, ..., 39, 41 *)
(* sqrt(1681) -> 41 *)
(* four corners -> off by (20, 20) *)

(* List.iter (fun conn -> Format.printf "%s@." (conn_to_string conn)) conns *)
