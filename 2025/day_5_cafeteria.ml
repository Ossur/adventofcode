(* #!/bin/env ocaml *)

let read_test_input () = 
  In_channel.with_open_bin "./Day_5_testinput.txt" In_channel.input_lines 

let read_real_input () = 
  In_channel.with_open_bin "./Day_5_input.txt" In_channel.input_lines 

let parse_input lines = 
  let is_not_empty_line = ((<>) "") in
  let ranges, ingredients = List.take_while is_not_empty_line lines, lines |> List.drop_while is_not_empty_line in
  let parse_range str = 
     match String.split_on_char '-' str with 
     | [a ; b ] -> int_of_string a, int_of_string b 
     | _ -> failwith @@ Printf.sprintf "Parsing of %s int range failed" str
  in
  ranges |> List.map parse_range, ingredients |> List.filter_map int_of_string_opt


(* Ranges may overlap, so merging overlapping ones simplifies things *)
let merge_overlapping ranges = 
  (* for ordering by From then To *)
  let sortAsc (af,at) (bf,bt) = match compare af bf with 
                                | 0 -> compare at bt 
                                | res -> res 
  in
  let rec accumulate_ranges acc (lo,hi) =
    match acc with
    | [] -> [(lo, hi)]
    | (cur_lo, cur_hi) :: acc_tl -> 
      if lo <= cur_hi then  (* merge *) 
        (cur_lo, max cur_hi hi) :: acc_tl 
      else (* push *)
        (lo, hi) :: acc
  in
  ranges |> List.sort sortAsc |> List.fold_left accumulate_ranges []


let count_fresh (ranges, ids) = 
  let processed_ranges = merge_overlapping ranges in
  let is_in_range id =
    List.exists (fun (i,j) -> i <= id && id <= j) processed_ranges
  in
  ids |> List.filter is_in_range |> List.length

let () =
  read_test_input () |> parse_input |> count_fresh |> Printf.printf "Quantity of fresh: %d\n";
  read_real_input () |> parse_input |> count_fresh |> Printf.printf "Quantity of fresh: %d\n";

  read_test_input () |> parse_input |> fst |> merge_overlapping 
                     |> List.fold_left (fun a (i,j) -> a + (1 + j - i)) 0 
                     |> Printf.printf "Total fresh items %d\n";
  read_real_input () |> parse_input |> fst |> merge_overlapping 
                     |> List.fold_left (fun a (i,j) -> a + (1 + j - i)) 0 
                     |> Printf.printf "Total fresh items %d\n";

