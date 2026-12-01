(* #!/bin/env ocaml *)

let read_test_input () = 
  In_channel.with_open_bin "./AoC2025_3_testinput.txt" In_channel.input_lines 

let read_real_input () = 
  In_channel.with_open_bin "./AoC2025_3_input.txt" In_channel.input_lines 

let rec pow n p = 
   match p with
   | 0 -> 1
   | 1 -> n 
   | _ -> n * (pow n (p - 1) )

let calculate_joltace batteries str = 
  let jolts = String.to_seq str |> Seq.map (fun c -> Char.code c - (Char.code '0')) |> Array.of_seq in
  let len =  Array.length jolts in
  let find_max i len arr = 
    let is_in_range idx = i <= idx && idx < (i + len) in
    let get_bigger (idxX, x) (idxY, y) = if (is_in_range idxY) && (x < y) then (idxY, y) else (idxX, x) in
    arr |> Array.mapi (fun i x -> (i,x)) |> Array.fold_left get_bigger (-1, 0)
  in
  let rec get_joltage joltage_so_far last_battery_idx batteries_left =  
    if batteries_left = 0 then
      joltage_so_far
    else
      let batteries_left = (batteries_left - 1) in
      let search_length = (len - (1 + last_battery_idx + batteries_left)) in
      let start_search_at_idx = last_battery_idx + 1 in
      let battery_idx, n = find_max start_search_at_idx search_length jolts in
      let joltage_so_far = joltage_so_far + (n * (pow 10 batteries_left)) in 
      get_joltage joltage_so_far battery_idx batteries_left
    (* let first_idx, first = find_max 0 (len - 1) jolts in *)
    (* let _, second =  find_max (first_idx + 1) (len - (first_idx+1)) jolts in *)
    (* (first * 10) + second *)
  in
  get_joltage 0 (-1) batteries

let () = 
  read_test_input () |> List.map (calculate_joltace 2) |> List.fold_left (+) 0 
                     |> Printf.printf "Part 1 test: %d\n";
  read_real_input () |> List.map (calculate_joltace 2) |> List.fold_left (+) 0 
                     |> Printf.printf "Part 2 real: %d\n";
  read_test_input () |> List.map (calculate_joltace 12) |> List.fold_left (+) 0 
                     |> Printf.printf "Part 1 test: %d\n";
  read_real_input () |> List.map (calculate_joltace 12) |> List.fold_left (+) 0 
                     |> Printf.printf "Part 2 real: %d\n";
