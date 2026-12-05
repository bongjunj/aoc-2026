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
  | Red -> "Red"
  | Orange -> "Orange"
  | Yellow -> "Yellow"
  | Green -> "Green"
  | Blue -> "Blue"
  | Violet -> "Violet"

let walk instr curr =
  let rec loop cntr curr =
    if curr = instr then (cntr, curr) else loop (cntr + 1) (next_waypoint curr)
  in
  loop 1 (next_waypoint curr)

let total_distance program =
  List.fold_left
    (fun (dist, curr) instr ->
      let steps, dest = walk instr curr in
      Format.printf "steps: %d, dest: %s@." steps (waypoint_to_string dest);
      (dist + steps, dest))
    (0, Red) program

let read_file filename =
  In_channel.with_open_text filename In_channel.input_all |> String.trim

let () =
  let input = read_file "input-2" in
  let program =
    input |> String.to_seq |> List.of_seq |> List.map parse_instruction
  in

  let total, curr = total_distance program in

  Format.printf "total: %d@." total;
  Format.printf "curr: %s@." (waypoint_to_string curr)
