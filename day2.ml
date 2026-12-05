(* robot, waypoints,  *)

type waypoint = Red | Orange | Yellow | Green | Blue | Violet
type program = waypoint list

let parse_instruction = function
  | 'r' -> Red
  | 'o' -> Orange
  | 'y' -> Yellow
  | 'g' -> Green
  | 'b' -> Blue
  | 'v' -> Violet
  | c ->
      Format.eprintf "char: %c@." c;
      failwith "invalid instruction"

let next_waypoint = function
  | Red -> Orange
  | Orange -> Yellow
  | Yellow -> Green
  | Green -> Blue
  | Blue -> Violet
  | Violet -> Red

let waypoint_to_string = function
  | Red -> "r"
  | Orange -> "o"
  | Yellow -> "y"
  | Green -> "g"
  | Blue -> "b"
  | Violet -> "v"

let program_to_string prog =
  List.map waypoint_to_string prog
  |> String.concat ""

(** distance from curr to instr *)
let walk instr curr =
  let rec loop cntr curr =
    if curr = instr then cntr else loop (cntr + 1) (next_waypoint curr)
  in
  loop 1 (next_waypoint curr)

let total_distance program =
  List.fold_left
    (fun (dist, curr) instr ->
      let steps = walk instr curr in
      (dist + steps, instr))
    (0, Red) program

module Counter = struct
  include Map.Make (struct
    type t = waypoint

    let compare = compare
  end)

  let counter instr cntr =
    cntr |> update instr (function None -> Some 1 | Some n' -> Some (n' + 1))

  let keys cntr =
    bindings cntr
    |> List.filter_map (fun (wp, cnt) -> if cnt > 0 then Some wp else None)

  let dec instr cntr =
    cntr
    |> update instr (function
      | None -> None
      | Some 1 -> None
      | Some n -> Some (n - 1))
end

let max_by f = function [] -> failwith "empty list" | x :: xs -> List.sort

let farthest curr instr_counter =
  let keys = Counter.keys instr_counter in
  let distances =
    keys
    |> List.map (fun key -> (key, walk key curr))
    |> List.sort (fun (k1, dist1) (k2, dist2) -> dist2 - dist1)
  in

  distances |> List.hd

let rearrange program =
  (* greedy works! any non-greedy choice always leads to suboptimal results.
     compare "rrv" and "rvr". In "rvr", "v" is a stop-by in the middle of the two reds.
     it is always better to go a full cycle! *)
  let instr_counter =
    program
    |> List.fold_left (fun cntr n -> Counter.counter n cntr) Counter.empty
  in
  instr_counter
  |> Counter.iter (fun waypoint cntr ->
      Format.eprintf "waypoint: %s, cntr: %d@."
        (waypoint_to_string waypoint)
        cntr);

  let rec loop curr acc instr_counter =
    if Counter.keys instr_counter = [] then acc
    else
      let next, dist = farthest curr instr_counter in
      Format.eprintf "curr: %s, farthest: %s, dist: %d@."
        (waypoint_to_string curr)
        (waypoint_to_string next) dist;
      loop next (next :: acc) (Counter.dec next instr_counter)
  in

  loop Red [] instr_counter |> List.rev

let read_file filename =
  In_channel.with_open_text filename In_channel.input_all |> String.trim

let program_of_string input =
  input |> String.to_seq |> List.of_seq |> List.map parse_instruction

let () =
  let rearranged_test1 = rearrange (program_of_string "vrvbvg") in
  let test1_output = (program_to_string rearranged_test1) in
  Format.eprintf "test1: %s@." test1_output;

  assert (test1_output = "rvvvbg")

let () =
  let rearranged_test2 = rearrange (program_of_string "groovyyoyo") in
  let dist, curr = total_distance rearranged_test2 in


  assert (dist = 55);

  let rearranged_test3 = rearrange (program_of_string "roygbvroygbvroygbv") in
  let dist, curr = total_distance rearranged_test3 in

  assert (dist = 103)

let () =
  let program = program_of_string (read_file "input-2") in
  
  let rearranged = rearrange program in
  List.iter (fun wp -> Format.eprintf "%s" (waypoint_to_string wp)) rearranged;
  Format.eprintf "@.";

  let total, curr = total_distance program in

  Format.printf "total: %d@." total;
  Format.printf "curr: %s@." (waypoint_to_string curr);

  let ra_total, ra_curr = total_distance rearranged in
  Format.printf "total: %d@." ra_total;
  Format.printf "curr: %s@." (waypoint_to_string ra_curr)

