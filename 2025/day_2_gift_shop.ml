#!/bin/env ocaml

let () = 

  let parse str = 
    let parse_range str = 
      match str |> String.split_on_char '-' |> List.map int_of_string with
      | [ a ; b ] -> a, b
      | _ -> failwith @@ Printf.sprintf "Bad input, %s did not parse as a range" str
    in
    str |> String.split_on_char ',' |> List.map parse_range
  in

  let digit_num x = 
    let rec h x n = if x = 0 then n else h (x / 10) (n + 1) in
    h x 0 
  in

  let rec pow n p = 
     match p with
     | 0 -> 1 
     | 1 -> n 
     | _ -> n * (pow n (p - 1))
  in

  let rec sum_of_invalids_in_range sum_so_far (i, j) = 
    if i > j then 
      sum_so_far
    else 
      let dig_n = digit_num i in 
      if dig_n mod 2 = 1 then 
          sum_of_invalids_in_range sum_so_far ((pow 10 dig_n), j)
      else
        (* here dig_n = 2 * n  *)
        let n = dig_n / 2 in
        let first_half = i / (pow 10 n) in 
        let second_half = i - (first_half * (pow 10 n)) in
        if first_half = second_half then 
          sum_of_invalids_in_range (sum_so_far + i) ((i + 1), j)
        else if first_half > second_half then 
          let min_i = first_half * (pow 10 n) + first_half in 
          sum_of_invalids_in_range sum_so_far (min_i, j)
        else
         sum_of_invalids_in_range sum_so_far ((i + 1), j)
  in

  let rec sum_of_actual_invalids_in_range (i, j) = 
      (* 
        Go over the range once for each factor, using length of j, then sum it up
      *)
      let pattern_lengths = 
        let max_num_length = digit_num j in
        Seq.ints 1 |> Seq.take (max_num_length /2) |> List.of_seq
      in

      let rec get_all_invalids all_so_far (i, j) pattern_length  =
        (* Printf.printf "get_all_invalids %d %d %d %d\n" (List.length all_so_far) i j pattern_length; *)
        if i > j then 
          all_so_far
        else 
          let i_len = (digit_num i) in
          match (i_len mod pattern_length) = 0 && i_len > pattern_length with
          | false -> get_all_invalids all_so_far (pow 10 i_len, j) pattern_length 
          | true -> 
              let base = pow 10 (i_len - pattern_length) in
              let pattern = i / base in
              let next_i = (pattern + 1) * base in
              let rec resolve_pattern num x = 
                 match num with 
                 | 0 -> x
                 | _ -> resolve_pattern (num - 1) (x + pattern*(pow 10 (pattern_length*(num-1))))
              in
              let resolved_pattern = resolve_pattern (i_len / pattern_length)  0 in
              let next_list = if i <= resolved_pattern && resolved_pattern <= j then 
                                resolved_pattern :: all_so_far 
                              else 
                                all_so_far 
              in
              get_all_invalids next_list (next_i , j) pattern_length
      in
      pattern_lengths |> List.map (get_all_invalids [] (i, j)) |> List.flatten 
                      |> List.sort_uniq (-) 
                      (* |> List.map (fun x -> Printf.printf "li: %d\n" x; x )  *)
                      |> List.fold_left (+) 0
                      (* |> List.fold_left (fun x y -> Printf.printf "%d\n" (x + y); x + y) 0 *)
  in

  let test_lines = In_channel.with_open_bin "./AoC2025_2_testinput.txt" In_channel.input_lines in 
  let lines = In_channel.with_open_bin "./AoC2025_2_input.txt" In_channel.input_lines in 

  let get_sum_of_all_invalids input_lines =
      input_lines |> List.map parse |> List.flatten 
               |> List.map (sum_of_invalids_in_range 0)
               |> List.fold_left (+) 0 
  in

  test_lines |> get_sum_of_all_invalids |> Printf.printf "Invalid test id sum: %d\n";
  lines |> get_sum_of_all_invalids |> Printf.printf "Actually the password: %d\n";

  let get_actual_sum_of_all_invalids input_lines =
      input_lines |> List.map parse |> List.flatten 
               |> List.map sum_of_actual_invalids_in_range
               (* |> List.fold_left (fun x y -> Printf.printf "%d\n" (x + y); x + y) 0 *)
               |> List.fold_left (+) 0 
  in
  test_lines |> get_actual_sum_of_all_invalids |> Printf.printf "Actual Invalid test id sum: %d\n";
  lines |> get_actual_sum_of_all_invalids |> Printf.printf "Actually Invalid id sum: %d\n";

