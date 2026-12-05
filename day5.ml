type button =
  | Append of string
  | Mult of string
  | Div of string
  | Subst of string * string
  | Oct
  | Bksp

let init = "0"

let int_of_string s =
  Format.eprintf "ios %s@." s;
  int_of_string s

let press button state =
  match button with
  | Append s -> if state = "0" then s else state ^ s
  | Mult s -> int_of_string state * int_of_string s |> string_of_int
  | Div s -> int_of_string state / int_of_string s |> string_of_int
  | Subst (a, b) ->
      String.to_seq state
      |> Seq.map (String.make 1)
      |> Seq.map (fun c -> if c = a then b else c)
      |> List.of_seq |> String.concat ""
  | Oct ->
      let n = int_of_string state in
      Format.asprintf "%o" n
  | Bksp ->
      let len = String.length state in
      if len = 1 then init else String.sub state 0 (len - 1)

let () =
  let s' = init |> press (Append "9") |> press Oct |> press Bksp in
  let s'' = init |> press (Append "9") |> press (Div "2") |> press (Div "2") in
  Format.eprintf "state: %s@." s';
  Format.eprintf "state: %s@." s''

module IntSet = Set.Make (Int)

let () =
  let buttons =
    [ Append "9"; Mult "9"; Div "2"; Subst ("1", "9"); Oct; Bksp ]
  in
  (* 0 button pressed: 0 *)
  (* 1 button pressed *)
  let one =
    buttons
    |> List.map (fun button -> press button init)
    |> List.map int_of_string
  in
  let two =
    buttons
    |> List.map (fun b1 ->
        buttons
        |> List.map (fun b2 ->
            List.fold_left (fun state curr -> press curr state) init [ b1; b2 ]))
    |> List.flatten |> List.map int_of_string
  in

  let three =
    buttons
    |> List.map (fun b1 ->
        buttons
        |> List.map (fun b2 ->
            buttons
            |> List.map (fun b3 ->
                List.fold_left
                  (fun state curr -> press curr state)
                  init [ b1; b2; b3 ])))
    |> List.flatten |> List.flatten |> List.map int_of_string
  in

  let sum =
    IntSet.of_list (one @ two @ three)
    |> IntSet.to_list |> List.fold_left ( + ) 0
  in

  Format.printf "%d@." sum

(* every number that they can reach with at most 3 button presses *)
