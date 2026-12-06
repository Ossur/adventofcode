let input =
  In_channel.with_open_bin "./day_4_testinput.txt" In_channel.input_lines

let get_factors_of n =
  List.init n (( + ) 1) |> List.filter (fun x -> n mod x = 0)

let can_repeat str len =
  let n = String.length str / len in
  let charr = String.to_seq str |> Array.of_seq in
  let is_compat pos =
    let rec colors i acc = 
    let colors =
      List.init n (fun i -> charr.(pos + (i * len))) |> List.filter (( <> ) '?')
    in
    match colors with [] -> true | h :: tl -> List.for_all (( = ) h) tl
  in
  List.init len is_compat |> List.for_all Fun.id

let instructions_required str =
  String.length str |> get_factors_of |> List.find (can_repeat str)

let () =
  input
  |> List.map instructions_required
  |> List.map (fun i ->
      Printf.printf "%d\n" i;
      i)
  |> List.fold_left ( + ) 0 |> Printf.printf "%d"
