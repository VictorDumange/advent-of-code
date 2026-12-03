open Tools

let is_inside grid i j =
  (i >= 0) &&
  (i < Grid.rows grid) &&
  (j >= 0) &&
  (j < Grid.cols grid)

let is_tree grid i j =
  (is_inside grid i j) &&
  ('#' = Grid.get i j grid)

let tree_positions grid =
  let res = ref [] in
  for i = 0 to (Grid.rows grid) - 1 do
    for j = 0 to (Grid.cols grid) - 1 do 
      if is_tree grid i j then 
        res := (i, j) :: !res
    done
  done;
  Array.of_list !res

let nb_squares grid =
  let tree_positions = tree_positions grid in
  let res = ref 0 in
  Array.iter (fun (x1, y1) ->
    let max_d = min (Grid.rows grid - 1 - x1) (Grid.cols grid - 1 - y1) in
    for d = 1 to max_d do
      if is_tree grid (x1 + d) y1
      && is_tree grid x1 (y1 + d)
      && is_tree grid (x1 + d) (y1 + d)
      then incr res
    done
  ) tree_positions;
  !res

type rot = Clockwise | CounterClockwise

type point = {
  x : int;
  y : int;
}

let make_point x y = 
  {x = x; y = y}

let seeds grid =
  let tree_positions = tree_positions grid in
  let nb_trees = Array.length tree_positions in
  let res = ref [] in
  for i = 0 to nb_trees - 1 do 
    let x1, y1 = Array.get tree_positions i in
    for j = 0 to nb_trees - 1 do 
      let x2, y2 = Array.get tree_positions j in
      if (x1 < x2 && y1 <= y2) then
        res := (make_point x1 y1, make_point x2 y2) :: !res
    done
  done;
  res

let rotate_90 (point : point) (pivot : point) (rot : rot) =
  let dx = point.x - pivot.x in
  let dy = point.y - pivot.y in

  let dx', dy' =
    match rot with
    | Clockwise -> (dy, -dx)
    | CounterClockwise -> (-dy, dx)
  in

  {
    x = pivot.x + dx';
    y = pivot.y + dy';
  }

let nb_rotated_squares grid =
  let seeds = seeds grid in
  let res = ref 0 in
  List.iter (fun (a, b) -> 
    let b_rotated = rotate_90 b a Clockwise in
    let a_rotated = rotate_90 a b CounterClockwise in
    if (
      (is_tree grid b_rotated.x b_rotated.y) &&
      (is_tree grid a_rotated.x a_rotated.y)
    ) 
    then incr res  
  ) !seeds;
  !res

let part1 input =
  let grid = Grid.parse input Fun.id in
  nb_squares grid

let part2 input =
  let grid = Grid.parse input Fun.id in
  nb_rotated_squares grid
