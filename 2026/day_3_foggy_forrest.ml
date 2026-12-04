#! /usr/bin/env ocaml

#use "./Grid.ml"

let input = In_channel.with_open_bin "./day_3_input.txt" In_channel.input_lines

let g = Grid.of_strings input

let is_tree (i, j) = g.data.(i).(j) = '#'

let count_squares (i, j) =
  let is_square size (i, j) =
    is_tree (i, j)
    && is_tree (i + size, j)
    && is_tree (i, j + size)
    && is_tree (i + size, j + size)
  in
  if is_tree (i, j) |> not then 0
  else
    let rec do_count size tally =
      if Grid.in_bounds g (i + size, j + size) then
        do_count (size + 1) (if is_square size (i, j) then tally + 1 else tally)
      else tally
    in
    do_count 1 0


let count_all_squares (i, j) =
  let is_tree_square side_vector up_and_leftmost_point =
    let i1,j1 as p1 = up_and_leftmost_point in
    let di, dj = side_vector in
    let i2, j2 as p2 = i1 + di, j1 + dj in
    let i3, j3 as p3 = i2 - dj, j2 + di in
    let i4, j4 as p4 = i3 - di, j3 - dj in
    let is_out pt = Grid.in_bounds g pt |> not in

    if is_out p1 || is_out p2 || is_out p3 || is_out p4 then
      None
    else
      Some (is_tree p1 && is_tree p2 && is_tree p3 && is_tree p4)
  in
  if is_tree (i, j) |> not then 0
  else
    let rec do_count side_vector tally =
      let di, dj = side_vector in
      let (next_di, next_dj) as next_side_vector = di - 1, dj + 1 in
      if next_di = -1 then
        if next_dj + i > g.width && next_dj + j > g.height then
          tally
        else
          do_count (next_dj, 0) tally
      else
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
