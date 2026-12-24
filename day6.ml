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

let read_lines filename =
  In_channel.with_open_text filename In_channel.input_lines

let parse_grid filename =
  let lines = List.map parse_line (read_lines filename) in
  lines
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

let bfs grid start max_depth =
  let q = Queue.create () in
  let seen = Hashtbl.create 64 in
  Queue.add (start, 0) q;
  Hashtbl.replace seen start ();

  while not (Queue.is_empty q) do
    let node, depth = Queue.pop q in
    if depth < max_depth then
      let vs = neighbors grid node in
      vs
      |> List.iter (fun v ->
          if not (Hashtbl.mem seen v) then (
            Hashtbl.replace seen v ();
            Queue.add (v, depth + 1) q))
  done;
  seen

let bfs' grid start =
  let q = Queue.create () in
  let seen = Hashtbl.create 64 in
  Queue.add (start, 0) q;
  Hashtbl.replace seen start 0;

  while not (Queue.is_empty q) do
    let node, dist = Queue.pop q in
    let vs = neighbors grid node in
    vs
    |> List.iter (fun v ->
        if not (Hashtbl.mem seen v) then (
          Hashtbl.replace seen v (dist + 1);
          Queue.add (v, dist + 1) q))
  done;
  seen


let sqrti n = n |> float_of_int |> sqrt |> int_of_float

let corners grid =
  grid
  |> IntMap.filter (fun id point ->
      match point with Corner _ -> true | _ -> false)
  |> IntMap.bindings |> List.map fst

let reduce f lst =
  match lst with
  | hd :: tl -> List.fold_left f hd tl
  | _ -> failwith "empty list"

let inter a b =
  let res = Hashtbl.create (Hashtbl.length a) in
  Hashtbl.iter (fun k () -> if Hashtbl.mem b k then Hashtbl.replace res k ()) a;
  res



(***************************************************)

(* part1, find the point reachable from the four corners within sqrt(N) steps *)
let () =
  let grid = parse_grid "./input-6" in
  grid
  |> IntMap.iter (fun id point -> Format.printf "%d -> %a@." id pp_point point);
  let size = IntMap.cardinal grid in
  let reach = sqrti size in
  Format.eprintf "size = %d, reach = %d@." size reach;
  let points = corners grid in
  let reachables =
    points
    |> List.map (fun corner_id ->
        Format.eprintf "corner: %d@." corner_id;
        bfs grid corner_id (reach - 1))
  in

  let intersect = reduce inter reachables in
  intersect |> Hashtbl.iter (fun k () -> Format.eprintf "intersect: %d@." k);

  let d2026 = bfs' grid 2026 in
  let d1 = Hashtbl.find d2026 1 in (* d(2026, 1) = 35 = |x-47|+|y-30|*)
  let d2 = Hashtbl.find d2026 2 in (* d(2026, 2) = 12 = |x-29|+|y-59|*)
  let d3 = Hashtbl.find d2026 3 in (* d(2026, 3) = 39 = |x-56|+|y-35|*)
  Format.eprintf "%d, %d, %d@." d1 d2 d3;

  let distances_from_1 = bfs' grid 1 in
  let d12 = Hashtbl.find distances_from_1 2 in
  Format.eprintf "%d@." d12;

  (* corners: 123, 520, 1321, 1547 *)
  let d123 = bfs' grid 123 in
  let d123_520 = Hashtbl.find d123 520 in
  let d123_1321 = Hashtbl.find d123 1321 in
  Format.eprintf "%d, %d@." d123_520 d123_1321; 

  let d123_1 = Hashtbl.find d123 1 in
  let d123_2 = Hashtbl.find d123 2 in
  let d123_3 = Hashtbl.find d123 3 in
  Format.eprintf "%d, %d, %d@." d123_1 d123_2 d123_3;

  let d1547 = bfs' grid 1547 in
  let d1547_1 = Hashtbl.find d1547 1 in
  let d1547_2 = Hashtbl.find d1547 2 in
  let d1547_3 = Hashtbl.find d1547 3 in
  Format.eprintf "%d, %d, %d@." d1547_1 d1547_2 d1547_3;

  let d2026_123 = Hashtbl.find d2026 123 in
  let d2026_1547 = Hashtbl.find d2026 1547 in
  let d2026_1321 = Hashtbl.find d2026 1321 in
  let d2026_520 = Hashtbl.find d2026 520 in
  Format.eprintf "%d, %d, %d, %d@." d2026_123 d2026_1547 d2026_1321 d2026_520;

  (* and solve the equations by hands... *)

  ()


