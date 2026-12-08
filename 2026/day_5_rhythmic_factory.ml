let input = In_channel.with_open_bin "./day_5_input.txt" In_channel.input_lines

module IntSet = Set.Make(Int)

let parse_commands commandstrings =
  let parse str =
    let sub at = String.sub str at 1 in
    match sub 1, sub 2 with
    | "*", m ->
      fun x -> x * (int_of_string m)
    | "/", m ->
      fun x -> x / (int_of_string m) 
    | m, "-" ->
      let n = str.[4] in
      let transform x = if x = m.[0] then n else x in
      fun x -> string_of_int x |> String.to_seq |> Seq.map transform |> String.of_seq |> int_of_string
    | "o", _ -> fun x -> Printf.sprintf "%o" x |> int_of_string 
    | "b", _ -> fun x -> x / 10
    | m, _ -> fun x -> x*10 + (int_of_string m)
  in
  commandstrings |> List.map parse |> Array.of_list

let try_all_up_to_three buttons res = 
  let button_qty = Array.length buttons in
  let len_1 = List.init button_qty (fun i -> [i]) in
  let len_2 = List.init button_qty (fun i -> len_1 |> List.map (fun li -> i::li)) |> List.flatten in
  let len_3 = List.init button_qty (fun i -> len_2 |> List.map (fun li -> i::li)) |> List.flatten in
  let all_possible_sequences = List.concat [ len_1; len_2; len_3 ] in
  let press_buttons button_idcs = 
    let press screen button_idx = buttons.(button_idx) screen in
    List.fold_left press 0 button_idcs
  in
  all_possible_sequences |> List.fold_left (fun set sequence -> IntSet.add (press_buttons sequence) set) res

let try_all_until_four_digits buttons res = 
  let button_qty = Array.length buttons in
  (* start from the set, then press all buttons and add the set, then keep iteratin of the set until iteration
     adds nothing new *)
  let press screen button_idx = 
    let newnum = buttons.(button_idx) screen in
    if (newnum / 10000) > 0 then screen else newnum
  in
  let press_all screen = List.init button_qty (press screen) in


  let rec press_all_on_set set last_newcomers = 
    let is_not_in_set i = IntSet.exists ((=) i) set |> not in
    if List.is_empty last_newcomers then 
     set 
    else 
      let newcomers = last_newcomers |> List.map press_all |> List.flatten |> List.filter is_not_in_set in
      press_all_on_set (IntSet.add_seq (List.to_seq newcomers) set) newcomers 
  in

  press_all_on_set res [0]

let () = 
  let buttons = List.hd input |>String.split_on_char ' ' |> parse_commands in 
  IntSet.of_list [0] |> try_all_up_to_three buttons |> (fun s -> IntSet.fold (+) s 0) |> Printf.printf "Part1: %d\n";
  IntSet.of_list [0] |> try_all_until_four_digits buttons |> (fun s -> IntSet.fold (+) s 0) |> Printf.printf "Part2: %d\n";
