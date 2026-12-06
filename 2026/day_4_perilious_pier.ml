let input = In_channel.with_open_bin "./day_4_input.txt" In_channel.input_lines

let get_every_n_ele arr n start =
  let len = Array.length arr in
  let rec add x acc = if x < len then add (x + n) (arr.(x) :: acc) else acc in
  add start [] |> List.rev

let find_shortest_repeatable str =
  let charr = String.to_seq str |> Array.of_seq in
  let is_compat len pos =
    let colors = get_every_n_ele charr len pos |> List.filter (( <> ) '?') in
    match colors with [] -> true | h :: tl -> List.for_all (( = ) h) tl
  in
  let is_len_compat n =
    let rec iter_from m =
      if m = n then true else if is_compat n m then iter_from (m + 1) else false
    in
    iter_from 0
  in
  let rec find_first_compat from =
    if is_len_compat from then from else find_first_compat (from + 1)
  in
  find_first_compat 1

let () =
  let t0 = Sys.time () in
  input
  |> List.map find_shortest_repeatable
  |> List.fold_left ( + ) 0
  |> Printf.printf "Part1: %d\n";

  let t1 = Sys.time () in
  Printf.printf "Part1 time: %.3fs\n" (t1 -. t0);

  input |> String.concat "" |> find_shortest_repeatable
  |> Printf.printf "Part2: %d\n";
  Printf.printf "Part2 time: %.3fs\n" (Sys.time () -. t1);

  Printf.printf "Total time: %.3fs\n" (Sys.time () -. t0)
