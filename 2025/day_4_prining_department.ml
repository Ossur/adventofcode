(* #!/bin/env ocaml *)

let read_test_input () = 
  In_channel.with_open_bin "./Day_4_testinput.txt" In_channel.input_lines 

let read_real_input () = 
  In_channel.with_open_bin "./Day_4_input.txt" In_channel.input_lines 

let parse_as_char_matrix line_list = 
  line_list |> List.map (fun x -> x |> String.to_seq |> Array.of_seq) |> Array.of_list

let print_array arr =
  arr |> Array.mapi (Printf.sprintf "%d: %c") |> Array.to_seq |> List.of_seq |> String.concat ", "

let print_matrix mtx = 
  Array.iteri (fun idx l -> Printf.printf "%d: %s \n" idx (print_array l))

let get_adj_points (i,j) = [ 
  i-1,j-1; 
  i,  j-1; 
  i+1,j-1; 
  i+1,j  ; 
  i+1,j+1; 
  i,  j+1; 
  i-1,j+1; 
  i-1,j 
]

let is_within_bounds mtx (i,j) = 
  let height = Array.length mtx in
  let width  = if height > 0 then Array.length mtx.(0) else 0 in
  i >= 0 && j >= 0 && i < width && j < height

let is_roll mtx (i,j) = if (is_within_bounds mtx (i,j)) && (mtx.(i).(j) = '@') then true else false 

let qty_of_rolls_in_adj mtx pnt = 
  get_adj_points pnt |> List.filter (is_roll mtx) |> List.length

let get_all_pts mtx = 
  let height = Array.length mtx in
  let width  = Array.length mtx.(0) in
  if not (Array.for_all (fun x -> width = (Array.length x)) mtx) then failwith "Not a matrix" else
  let rec produce_points i j li = 
    match i = (width-1), j = (height-1) with
    | true, true -> (i,j)::li
    | true, false -> produce_points 0 (j+1) ((i,j)::li)
    | false, _ -> produce_points (i+1) j ((i,j)::li)
  in
  produce_points 0 0 [ ] 

let apply_to_all_pts map mtx = 
  get_all_pts mtx |> List.map (map mtx)

let filter_pts filter mtx = 
  get_all_pts mtx |> List.filter (filter mtx)



let is_removable mtx pt = (is_roll mtx pt) && (4 > (qty_of_rolls_in_adj mtx pt))

let part1 inpt = 
  inpt |> parse_as_char_matrix
       |> filter_pts is_removable
       (* |> List.map (fun (i,j) -> Printf.printf " %d,%d \n" i j; i,j ) *)
       |> List.length
       |> Printf.printf "%d\n" |> ignore



let part2_func inpt =

  (* Note: the List.extists here made this solution really slow for real input. 
     Beware that OCaml lists are not ArrayLists and a Set/Map should have been used *)
  let is_unremoved_roll mtx removed pt = (is_roll mtx pt) && not (List.exists ((=) pt) removed) in


  let qty_of_unremoved_rolls_in_adj mtx pnt removed = 
    get_adj_points pnt |> List.filter (is_unremoved_roll mtx removed) |> List.length
  in

  let is_removable removed mtx pt = 
    (is_unremoved_roll mtx removed pt) && 
    (4 > (qty_of_unremoved_rolls_in_adj mtx pt removed))
  in

  let rec remove_all mx already_removed =
    let removed = filter_pts (is_removable already_removed) mx in
    match removed with 
    | [] -> already_removed
    | _ -> remove_all mx (already_removed@removed)
  in
  remove_all (parse_as_char_matrix inpt) [] |> List.length |> Printf.printf "%d\n" |> ignore

let part2_func2 inpt =
  (* Hashtbl as a hash set: keys are points, value is unit.
     Hashtbl.replace is a no-op if the key is already there. *)
  let removed = Hashtbl.create 1024 in

  let is_unremoved_roll mtx pt = (is_roll mtx pt) && not (Hashtbl.mem removed pt) in

  let qty_of_unremoved_rolls_in_adj mtx pnt =
    get_adj_points pnt |> List.filter (is_unremoved_roll mtx) |> List.length
  in

  let is_removable mtx pt =
    (is_unremoved_roll mtx pt) &&
    (4 > (qty_of_unremoved_rolls_in_adj mtx pt))
  in

  let rec remove_all mx =
    let to_remove = filter_pts is_removable mx in
    match to_remove with
    | [] -> ()
    | _ -> List.iter (fun pt -> Hashtbl.replace removed pt ()) to_remove;
           remove_all mx
  in
  remove_all (parse_as_char_matrix inpt);
  Hashtbl.length removed |> Printf.printf "%d\n" |> ignore

let part2_mut inpt =

  let rec remove_all mx cnt =
    let removed = filter_pts is_removable mx in
    List.iter (fun (i,j) -> mx.(i).(j) <- '.') removed;
    match List.length removed with 
    | 0 -> cnt
    | r -> remove_all mx (r + cnt)
  in
  remove_all (parse_as_char_matrix inpt) 0 |> Printf.printf "%d\n" |> ignore

let () =
  read_test_input () |> part1;
  read_real_input () |> part1;
  read_test_input () |> part2_mut;
  read_real_input () |> part2_mut;
  read_test_input () |> part2_func2;
  read_real_input () |> part2_func2;

