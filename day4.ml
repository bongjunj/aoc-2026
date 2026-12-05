type color = Red | Orange | Yellow | Green | Blue | Violet | Unknown
type barcode = color list

let color_of_char = function
  | 'r' -> Red
  | 'o' -> Orange
  | 'y' -> Yellow
  | 'g' -> Green
  | 'b' -> Blue
  | 'v' -> Violet
  | '?' -> Unknown
  | _ -> failwith "invalid char"

let string_of_color = function
  | Red -> "r"
  | Orange -> "o"
  | Yellow -> "y"
  | Green -> "g"
  | Blue -> "b"
  | Violet -> "v"
  | Unknown -> "?"

let parse_barcode s = String.to_seq s |> Seq.map color_of_char |> List.of_seq

exception Color_conflict

let subst state color j =
  match state.(j) with
  | Unknown -> state.(j) <- color
  | c when c = color -> ()
  | _ ->
      Format.eprintf "conflict at j = %d (color = %s)@." j
        (string_of_color color);
      raise Color_conflict

let propagate barcode step =
  let state = Array.of_list barcode in
  let len = Array.length state in
  for i = 0 to len - 1 do
    let color = state.(i) in
  if color <> Unknown then (
    
    let j = ref i in
    while !j < len do
      subst state color !j;
      j := !j + step
    done)
  done;
  true

let check_step barcode step =
  Format.eprintf "check step = %d@." step;
  try propagate barcode step with Color_conflict -> false

let min_instrs barcode =
  let max_step = List.length barcode in
  Seq.ints 1 |> Seq.take max_step |> Seq.find (check_step barcode) |> Option.get

(* List.init max_step (fun i -> i) *)
(* |> List.fold_left check_step 1 *)

(* set constraint: we can always make a pattern using already used colors *)
(* position constraint: i, i + k, i + 2k, ... *)
let () =
  let barcode = parse_barcode "rgbrgbrgbr" in
  let n = min_instrs barcode in
  Format.eprintf "n = %d@." n;
  assert (n = 3)

let () =
  let barcode = parse_barcode "v???bv" in
  let n = min_instrs barcode in
  Format.eprintf "n = %d@." n;
  assert (n = 3)

let () =
  let barcode = parse_barcode "?????" in
  let n = min_instrs barcode in
  assert (n = 1)

let () =
  let barcode = parse_barcode "??b?????" in
  let n = min_instrs barcode in
  assert (n = 1)

let () =
  let barcode = parse_barcode "??bg?v??" in
  let n = min_instrs barcode in
  assert (n = 4)
let () =
  let barcode = parse_barcode "?rv" in
  let n = min_instrs barcode in
  assert (n = 2)


let () =
  let lines = In_channel.with_open_text "./input-4" In_channel.input_lines in
  let barcodes = List.map parse_barcode lines in
  let answers = List.map min_instrs barcodes in
  List.fold_left ((+)) 0 answers
  |> Format.printf "answer: %d@."


