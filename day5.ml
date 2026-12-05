type button =
  | Append of string
  | Mult of string
  | Div of string
  | Subst of string * string
  | Oct
  | Bksp

let button_of_string s =
  match s with
  | "[oct]" -> Oct
  | "[bksp]" -> Bksp
  | s ->
      let c = String.get s 1 in
      if c = '*' then
        let n = String.get s 2 in
        Mult (String.make 1 n)
      else if c = '/' then
        let n = String.get s 2 in
        Div (String.make 1 n)
      else
        let k = String.get s 2 in
        if k = ']' then Append (String.make 1 c)
        else
          let d = String.get s 4 in
          Subst (String.make 1 c, String.make 1 d)

let init = "0"

(* let int_of_string s = *)
(*   Format.eprintf "ios %s@." s; *)
(*   int_of_string s *)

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

let press button state =
  let state' = press button state in
  if String.length state' > 4 then state else state'

let () =
  let s' = init |> press (Append "9") |> press Oct |> press Bksp in
  let s'' = init |> press (Append "9") |> press (Div "2") |> press (Div "2") in
  Format.eprintf "state: %s@." s';
  Format.eprintf "state: %s@." s''

module IntSet = Set.Make (Int)
module StringSet = Set.Make (String)

let grow buttons states =
  StringSet.to_list states
  |> List.map (fun state ->
         buttons |> List.map (fun button -> press button state))
  |> List.flatten
  |> StringSet.of_list

let rec fixpoint buttons states =
  let states' = grow buttons states in
  if states' = states then states'
  else fixpoint buttons states'

let () =
  let buttons =
    [ Append "9"; Mult "9"; Div "2"; Subst ("1", "9"); Oct; Bksp ]
  in
  init
  |> StringSet.singleton
  |> grow buttons
  |> grow buttons
  |> grow buttons
  |> StringSet.to_list
  |> List.map int_of_string
  |> List.fold_left ((+)) 0
  |> Format.eprintf "%d@.";

  fixpoint buttons (StringSet.singleton init)
  |> StringSet.to_list
  |> List.map int_of_string
  |> List.fold_left ((+)) 0
  |> Format.eprintf "%d@."


let () =
  let buttons =
    [ Append "9"; Mult "9"; Div "2"; Subst ("1", "9"); Oct; Bksp ]
  in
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

let read_file filename =
  In_channel.with_open_text filename In_channel.input_all |> String.trim

let () =
  let buttons = read_file "./input-5" |> String.split_on_char ' ' |> List.map button_of_string in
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

  Format.printf "%d@." sum;

  let state = StringSet.singleton init in

  state
  |> fixpoint buttons 
  |> StringSet.to_list
  |> List.map int_of_string
  |> List.fold_left ((+)) 0
  |> Format.eprintf "%d@."

(* every number that they can reach with at most 3 button presses *)
