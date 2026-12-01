(* #!/bin/env ocaml *)

let read_lines_of from = In_channel.with_open_bin from In_channel.input_lines

let print_list = List.map (fun e -> Printf.printf "%d\n" e; e)
let print_map = List.map (fun (a,b) -> Printf.printf "%d: %d\n" a b; (a,b))

let count_ids counts id = 
    match counts with 
    | (last_id,freq)::tl -> if last_id <> id then (id, 1)::counts else (last_id, freq+1)::tl
    | [] -> [(id,1)]

let count_freq li = li |> List.sort Int.compare 
                       |> List.fold_left count_ids [] 
                       |> List.sort (fun (_,f1) (_,f2) -> Int.compare f2 f1)

let part1 lines = 
      lines |> List.map int_of_string |> count_freq 
            |> List.take 3 |> List.map fst |> List.fold_left Int.mul 1 
            |> Printf.printf "%d"

let () = 
  read_lines_of "./Day_1_testinput.txt" |> part1;
  read_lines_of "./Day_1_input.txt" |> part1;
