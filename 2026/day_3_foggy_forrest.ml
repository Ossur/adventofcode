#! /usr/bin/env ocaml

#use "./Grid.ml"

let input = In_channel.with_open_bin "./day_3_input.txt" In_channel.input_lines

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


let count_all_squares (i, j) =
  let is_tree (i, j) = g.data.(i).(j) = '#' in
  let get_square_points side_vector up_and_leftmost_point = 
    let i1,j1 = up_and_leftmost_point in
    let di, dj = side_vector in
    let i2, j2 = i1 + di, j1 + dj in
    let i3, j3 = i2 - dj, j2 + di in
    let i4, j4 = i3 - di, j3 - dj in
    [ i1,j1 ; i2,j2 ; i3,j3 ; i4,j4 ]
  in
  let is_tree_square side_vector up_and_leftmost_point =
    let points = get_square_points  side_vector up_and_leftmost_point in
    if not @@ List.for_all (Grid.in_bounds g) points then
      None
    else
      Some (List.for_all is_tree points)
  in
  if not @@ is_tree (i, j) then 0
  else
    let rec do_count side_vector tally =
      let di, dj = side_vector in
      if di = 0 then 
        if dj >= (max g.width g.height) then
          tally
        else 
          do_count (dj+1, 0) tally
      else
        let next_side_vector = di - 1, dj + 1 in
        match is_tree_square side_vector (i,j) with
        | None | Some false -> do_count next_side_vector tally
        | Some true -> do_count next_side_vector (tally + 1)
    in
    do_count (1,0) 0

let () =
  Grid.coords_lr_tb g |> List.map count_squares |> List.fold_left ( + ) 0
  |> Printf.printf "%d\n";
  Grid.coords_lr_tb g |> List.map count_all_squares |> List.fold_left ( + ) 0
  |> Printf.printf "With all rotations: %d\n";
