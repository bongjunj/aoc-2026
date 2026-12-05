let parse_file filename =
  In_channel.with_open_text filename In_channel.input_lines
  |> List.map int_of_string

module Counter = struct
  include Map.Make (Int)

  let counter n cntr =
    cntr |> update n (function None -> Some 1 | Some n' -> Some (n' + 1))
end

let () =
  let nums = parse_file "./input-1" in
  let counter =
    nums |> List.fold_left (fun cntr n -> Counter.counter n cntr) Counter.empty
  in

  let counted = Counter.to_list counter in
  let top_three =
    counted |> List.sort (fun (_, cnt1) (_, cnt2) -> cnt2 - cnt1) |> List.take 3
  in
  let bot_three =
    counted |> List.sort (fun (_, cnt1) (_, cnt2) -> cnt1 - cnt2) |> List.take 3
  in

  List.iter
    (fun (n, cnt) -> Format.printf "answer: %d, cnt: %d@." n cnt)
    top_three;
  List.iter
    (fun (n, cnt) -> Format.printf "answer: %d, cnt: %d@." n cnt)
    bot_three;

  let prod1 = top_three |> List.fold_left (fun n (m, _) -> n * m) 1 in
  let prod2 = bot_three |> List.fold_left (fun n (m, _) -> n * m) 1 in
  Format.printf "%d@." prod1;
  Format.printf "%d@." prod2;

