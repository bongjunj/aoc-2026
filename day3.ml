type obj = Tree | Ground
type forest = obj array array

let obj_of_char = function
  | '#' -> Tree
  | '.' -> Ground
  | _ -> failwith "invalid char"

let obj_to_char = function Tree -> '#' | Ground -> '.'

let read_file filename =
  In_channel.with_open_text filename In_channel.input_lines

let parse_line line =
  line |> String.trim |> String.to_seq |> Seq.map obj_of_char |> List.of_seq

let parse_forest lines =
  let rows = List.map parse_line lines in
  rows |> List.map (fun row -> Array.of_list row) |> Array.of_list

let tree_columns row =
  row
  |> Array.mapi (fun col obj -> (col, obj))
  |> Array.to_list
  |> List.filter (function _, Tree -> true | _ -> false)
  |> List.map fst |> Array.of_list

let pairs arr =
  let len = Array.length arr in
  let result = ref [] in
  for i = 0 to len - 1 do
    for j = i + 1 to len - 1 do
      result := (arr.(i), arr.(j)) :: !result
    done
  done;
  !result

let tree_pairs row = row |> tree_columns |> pairs

let exists x y forest =
  let len = Array.length forest in
  0 <= x && x < len && 0 <= y && y < len && forest.(x).(y) = Tree

(* look for pair points in the right-bottom rectangle *)
let find_pairs i j forest =
  let len = Array.length forest in
  let result = ref [] in
  for i' = i to len - 1 do
    for j' = j + 1 to len - 1 do
      if forest.(i').(j') = Tree then result := (i', j') :: !result
    done
  done;
  !result |> List.rev

let count_squares forest =
  let len = Array.length forest in
  let count = ref 0 in
  for i = 0 to len - 1 do
    for j = 0 to len - 1 do
      if forest.(i).(j) = Tree then (
        Format.eprintf "i: %d, j: %d@." i j;
        let pairs = find_pairs i j forest in
        let squares =
          pairs
          |> List.filter (fun (i', j') ->
              (* Format.eprintf "i': %d, j': %d@." i' j'; *)
              let dx = j' - j in
              let dy = i' - i in

              (* Format.eprintf "i + dx: %d, j - dy: %d@." (i + dx) (j - dy); *)
              (* Format.eprintf "i' + dx: %d, j' - dy: %d@." (i' + dx) (j' - dy); *)

              (* check the pair can construct a rectangle *)
              let matched =
                dx > 0
                && exists (i + dx) (j - dy) forest
                && exists (i' + dx) (j' - dy) forest
              in
              if matched then (
                Format.eprintf "matched (i: %d, j: %d, i': %d, j': %d)!@." i j
                  i' j';
                true)
              else false)
          |> List.length
        in
        count := squares + !count)
    done
  done;

  !count

let count_square_old forest =
  forest
  |> Array.mapi (fun r row ->
      let tuples = tree_pairs row in
      Format.eprintf "r: %d, tuples: %d@." r (List.length tuples);
      tuples
      |> List.iter (fun (x1, x2) -> Format.eprintf "x1: %d, x2: %d@." x1 x2);

      tuples
      |> List.map (fun (x1, x2) ->
          let jump = x2 - x1 in
          if r + jump >= Array.length forest then 0
          else if forest.(r + jump).(x1) = Tree && forest.(r + jump).(x2) = Tree
          then 1
          else 0)
      |> List.fold_left ( + ) 0)
  |> Array.fold_left ( + ) 0

let () =
  let input = [ "#.#.#"; "....."; "#.#.#"; "....."; "#.#.#" ] in
  let forest = parse_forest input in
  let cnt = count_squares forest in
  Format.eprintf "cnt: %d@." cnt;
  assert (cnt = 6)

let () =
  let input =
    [
      "#######";
      "#######";
      "#######";
      "#######";
      "#######";
      "#######";
      "#######";
    ]
  in
  let forest = parse_forest input in
  let cnt = count_squares forest in
  Format.eprintf "cnt: %d@." cnt;
  assert (cnt = 196)

let () =
  let input = [ "#.###"; ".##.#"; "##.##"; ".#.#."; ".##.#" ] in
  let forest = parse_forest input in
  let cnt = count_squares forest in
  assert (cnt = 5)

let () =
  let content = read_file "input-3" in
  let forest = parse_forest content in
  let cnt = count_squares forest in
  Format.eprintf "cnt: %d@." cnt
