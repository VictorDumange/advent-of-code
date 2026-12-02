let pattern = "roygbv"

let pattern_length = 
  String.length pattern

let next_pattern_pos waypoint =
  String.index pattern waypoint

let current_pattern_pos current_pos =
  current_pos mod pattern_length

let offset current_pattern_pos next_pattern_pos =
  if current_pattern_pos = next_pattern_pos then
    pattern_length
  else
    let diff = next_pattern_pos - current_pattern_pos in
    (diff + pattern_length) mod pattern_length

let instruction program ip =
  (String.get program ip)

let is_terminated program ip =
  ip = String.length program

let distance program =

  let rec travel ip current_pos =
    if (is_terminated program ip) then current_pos
    else
      let current_pattern_pos = current_pattern_pos current_pos in
      let next_pattern_pos = next_pattern_pos (instruction program ip) in
      let next_pos = current_pos + (offset current_pattern_pos next_pattern_pos) in
      travel (ip + 1) next_pos
  in

  travel 0 0

let waypoint index =
  String.get pattern index

let has_waypoint program waypoint =
  String.exists (fun c -> c = waypoint) program

let furthest_waypoint_pos program pattern_pos =

  let rec aux dist =
    if dist = 0 then failwith "error"
    else
      let next_pattern_pos = (pattern_pos + dist) mod pattern_length in
      let waypoint = waypoint next_pattern_pos in
      if (has_waypoint program waypoint) then next_pattern_pos
      else aux (dist - 1)
  in

  aux pattern_length

let remaining_program program (furthest_waypoint : char) =

  let furthest_waypoint_pos = String.index program furthest_waypoint in

  (*remove waypoint located at furthest_waypoint_pos*)
  let lhs = String.sub program 0 furthest_waypoint_pos in
  let rhs = String.sub 
    program 
    (furthest_waypoint_pos + 1) 
    (String.length program - (furthest_waypoint_pos + 1)) in
  String.concat "" [lhs; rhs]

let rec rearrange program =
  (*
  * find waypoint in program that would increase the distance 
  * by the largest offset, then pick this waypoint as next in 
  * the rearranged program, recurse on the remaining program
  *)
  let rec aux pgrm waypoint_pos = 
    if (0 = String.length pgrm) then []
    else 
      let furthest_waypoint_pos = furthest_waypoint_pos pgrm waypoint_pos in
      let furthest_waypoint = waypoint furthest_waypoint_pos in
      let remaining_program = remaining_program pgrm furthest_waypoint in
      (waypoint furthest_waypoint_pos) :: (aux remaining_program furthest_waypoint_pos)
  in

  String.of_seq (List.to_seq  (aux program 0))

let part1 program =
  distance program

let part2 program =
  let arranged_program = rearrange program in
  distance arranged_program

