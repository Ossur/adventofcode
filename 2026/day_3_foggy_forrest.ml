#! /usr/bin/env ocaml

let input = In_channel.with_open_bin "./day_3_input.txt" In_channel.input_lines

module Grid = struct
  type 'a grid = { data : 'a array array; height : int; width : int }

  (* Usage example  
     let a_grid = Grid.of_rows some_list_of_lists in  
     print_int a_grid.%(0,1); 
     a_grid.%(0,1) <- 123;
  *)
  let ( .%() ) g (i, j) = g.data.(i).(j)
  let ( .%()<- ) g (i, j) v = g.data.(i).(j) <- v

  (* Validates rectangularity ONCE, at construction *)
  let of_rows rows =
    let data = Array.of_list (List.map Array.of_list rows) in
    let height = Array.length data in
    let width = if height = 0 then 0 else Array.length data.(0) in
    if not (Array.for_all (fun r -> Array.length r = width) data) then
      failwith "Grid creation failed: Rows are not all the same length";
    { data; height; width }

  let of_mapped_strings map_char lines =
    let line_to_row line =
      String.to_seq line |> Seq.map map_char |> List.of_seq
    in
    lines |> List.map line_to_row |> of_rows

  let of_strings = of_mapped_strings (fun c -> c)
  let in_bounds g (i, j) = 0 <= i && i < g.height && 0 <= j && j < g.width

  (* ---------- coordinate lists ---------- *)

  (* Grouped: each inner list is one row (or column), in the given direction.
     Pair these with List.map / List.filter / List.fold_left to traverse,
     map, or search the grid in any order without dedicated functions. *)
  let coord_rows_lr_tb g =
    List.init g.height (fun i -> List.init g.width (fun j -> (i, j)))

  let coord_rows_lr_bt g =
    List.init g.height (fun i ->
        List.init g.width (fun j -> (g.height - 1 - i, j)))

  let coord_rows_rl_tb g =
    List.init g.height (fun i ->
        List.init g.width (fun j -> (i, g.width - 1 - j)))

  let coord_rows_rl_bt g =
    List.init g.height (fun i ->
        List.init g.width (fun j -> (g.height - 1 - i, g.width - 1 - j)))

  let coord_cols_tb_lr g =
    List.init g.width (fun j -> List.init g.height (fun i -> (i, j)))

  let coord_cols_tb_rl g =
    List.init g.width (fun j ->
        List.init g.height (fun i -> (i, g.width - 1 - j)))

  let coord_cols_bt_lr g =
    List.init g.width (fun j ->
        List.init g.height (fun i -> (g.height - 1 - i, j)))

  let coord_cols_bt_rl g =
    List.init g.width (fun j ->
        List.init g.height (fun i -> (g.height - 1 - i, g.width - 1 - j)))

  (* Flat: all coordinates in one list, in the given scan order.
     Naming: first pair is the fast (inner) axis, second pair the slow (outer) axis,
     e.g. coords_lr_tb scans each row left-to-right, rows top-to-bottom.
     Generated directly from a flat index k (row-major: i = k / width, j = k mod width;
     column-major: i = k mod height, j = k / height), so no intermediate
     list-of-lists is built and no List.concat pass is needed. *)
  let coords_lr_tb g =
    List.init (g.height * g.width) (fun k -> (k / g.width, k mod g.width))

  let coords_lr_bt g =
    List.init (g.height * g.width) (fun k ->
        (g.height - 1 - (k / g.width), k mod g.width))

  let coords_rl_tb g =
    List.init (g.height * g.width) (fun k ->
        (k / g.width, g.width - 1 - (k mod g.width)))

  let coords_rl_bt g =
    List.init (g.height * g.width) (fun k ->
        (g.height - 1 - (k / g.width), g.width - 1 - (k mod g.width)))

  let coords_tb_lr g =
    List.init (g.height * g.width) (fun k -> (k mod g.height, k / g.height))

  let coords_tb_rl g =
    List.init (g.height * g.width) (fun k ->
        (k mod g.height, g.width - 1 - (k / g.height)))

  let coords_bt_lr g =
    List.init (g.height * g.width) (fun k ->
        (g.height - 1 - (k mod g.height), k / g.height))

  let coords_bt_rl g =
    List.init (g.height * g.width) (fun k ->
        (g.height - 1 - (k mod g.height), g.width - 1 - (k / g.height)))

  let print g fmt =
    coords_lr_tb g
    |> List.iter (fun (i, j) ->
        Printf.printf fmt g.%(i, j);
        if j = g.width - 1 then Printf.printf "\n")
end

let g = Grid.of_strings input

let count_squares (i, j) =
  let is_tree (i, j) = g.data.(i).(j) = '#' in
  let is_square size (i, j) =
    is_tree (i, j)
    && is_tree (i + size, j)
    && is_tree (i, j + size)
    && is_tree (i + size, j + size)
  in
  if not @@ is_tree (i, j) then 0
  else
    let rec do_count size tally =
      if Grid.in_bounds g (i + size, j + size) then
        do_count (size + 1) (if is_square size (i, j) then tally + 1 else tally)
      else tally
    in
    do_count 1 0

let () =
  Grid.coords_lr_tb g |> List.map count_squares |> List.fold_left ( + ) 0
  |> Printf.printf "%d"
