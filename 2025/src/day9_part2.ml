type vec2 = int * int

let string_of_vec2 (string : string) : vec2 =
  match String.split_on_char ',' string with
  | [ a; b ] -> (int_of_string a, int_of_string b)
  | _ -> raise (Invalid_argument "Invalid puzzle input")

type direction = Right | Down | Left | Up

type wall = vec2 * vec2

let construct_wall p1 p2 =
  let x1, y1 = p1 in
  let x2, y2 = p2 in
  assert (x1 = x2 || y1 = y2);
  assert (not (x1 = x2 && y1 = y2));
  (p1, p2)

let vec2_list_rectangle (list : vec2 list) : vec2 * vec2 =
  let left = ref max_int in
  let right = ref 0 in
  let upper = ref max_int in
  let lower = ref 0 in
  List.iter
    (fun vec2 ->
      let x, y = vec2 in
      if x > !right then right := x;
      if x < !left then left := x;
      if y > !lower then lower := y;
      if y < !upper then upper := y)
    list;
  ((!left, !upper), (!right, !lower))

let construct_walls (list : vec2 list) : wall list =
  let output = ref [] in
  let (left, upper), (right, lower) = vec2_list_rectangle list in
  for i = left to right do
    let points =
      list
      |> List.find_all (fun vec2 ->
          let x, _ = vec2 in
          x = i)
      |> List.sort (fun lhs rhs ->
          let _, y1 = lhs in
          let _, y2 = rhs in
          compare y1 y2)
    in
    if not @@ List.is_empty points then
      output :=
        construct_wall (List.nth points 0)
          (List.nth points (List.length points - 1))
        :: !output
  done;
  for i = upper to lower do
    let points =
      list
      |> List.find_all (fun vec2 ->
          let _, y = vec2 in
          y = i)
      |> List.sort (fun lhs rhs ->
          let x1, _ = lhs in
          let x2, _ = rhs in
          compare x1 x2)
    in
    if not @@ List.is_empty points then
      output :=
        construct_wall (List.nth points 0)
          (List.nth points (List.length points - 1))
        :: !output
  done;
  !output

let wall_is_right_from (from : vec2) (wall : wall) =
  let tx, ty = from in
  let (x1, y1), (x2, y2) = wall in
  if x1 <> x2 then false
  else
    if y1 > y2 then ty >= y2 && ty <= y1 && tx >= x1
    else ty >= y1 && ty <= y2 && tx >= x1

let wall_is_left_from (from : vec2) (wall : wall) =
  let tx, ty = from in
  let (x1, y1), (x2, y2) = wall in
  if x1 <> x2 then false
  else
    if y1 > y2 then ty >= y2 && ty <= y1 && tx <= x1
    else ty >= y1 && ty <= y2 && tx <= x1

let wall_is_down_from (from : vec2) (wall : wall) =
  let tx, ty = from in
  let (x1, y1), (x2, y2) = wall in
  if y1 <> y2 then false
  else
    if x1 > x2 then tx >= x2 && tx <= x1 && ty <= y1
    else tx >= x1 && tx <= x2 && ty <= y1

let wall_is_up_from (from : vec2) (wall : wall) =
  let tx, ty = from in
  let (x1, y1), (x2, y2) = wall in
  if y1 <> y2 then false
  else
    if x1 > x2 then tx >= x2 && tx <= x1 && ty >= y1
    else tx >= x1 && tx <= x2 && ty >= y1

let is_wall_in_direction = function
  | Right -> wall_is_right_from
  | Left -> wall_is_left_from
  | Down -> wall_is_down_from
  | Up -> wall_is_up_from

let search_for_wall_in_direction (walls : wall list) (start : vec2)
    (direction : direction) : wall option =
  List.find_opt (is_wall_in_direction direction start) walls

let is_inside_walls (walls : wall list) (point : vec2) : bool =
  let result =
    [ Right; Down; Left; Up ]
    |> List.map (search_for_wall_in_direction walls point)
    |> List.map Option.is_some
    |> List.find_all (( = ) false)
    |> List.length |> ( = ) 0
  in
  result

let compute_area (rect : vec2 * vec2) =
  let (x1, y1), (x2, y2) = rect in
  (Int.abs (y2 - y1) + 1) * (Int.abs (x2 - x1) + 1)

let compare_areas x y = compare (compute_area x) (compute_area y)

let construct_rectangles (red_tiles : vec2 list) : (vec2 * vec2) list =
  let list = ref [] in
  List.iteri
    (fun i x ->
      List.iteri (fun j y -> if j >= i then list := (y, x) :: !list) red_tiles)
    red_tiles;
  !list |> List.sort compare_areas |> List.rev

let rec wall_is_correct_for_all (f : vec2 -> bool) (wall : vec2 * vec2) : bool =
  try
    let (x1, y1), (x2, y2) = wall in
    if x1 = x2 && y1 == y2 then f (x1, y1)
    else
        if y1 = y2 then
        if x1 > x2 then wall_is_correct_for_all f ((x2, y2), (x1, y1))
        else (
            for i = x1 to x2 do
            if not @@ f (i, y1) then raise Exit
            done; true)
        else if y1 > y2 then wall_is_correct_for_all f ((x2, y2), (x1, y1))
        else (
        for i = y1 to y2 do
            if not @@ f (x1, i) then raise Exit
        done; true)
    with Exit -> false

let into_correct_rect (rect : vec2 * vec2) : vec2 * vec2 =
  let (y1, x1), (y2, x2) = rect in
  if y1 > y2 && x1 > x2 then ((y2, x2), (y1, x1))
  else if y2 > y1 && x1 > x2 then ((y1, x2), (y2, x1))
  else if y1 > y2 && x1 > x2 then ((y2, x1), (y1, x2))
  else rect

let rectangle_perimiter_is_correct_for_all (f : vec2 -> bool) (rect : vec2 * vec2) : bool =
  let (upper, left), (lower, right) = rect in
  wall_is_correct_for_all f ((upper, left), (upper, right)) &&
  wall_is_correct_for_all f ((lower, right), (upper, right)) && 
  wall_is_correct_for_all f ((lower, left), (lower, right)) &&
  wall_is_correct_for_all f ((lower, left), (upper, left))

let is_rectangle_correct (walls : wall list) (rect : vec2 * vec2) : bool =
  rect |> into_correct_rect |> rectangle_perimiter_is_correct_for_all (is_inside_walls walls)

let solve (input : vec2 list) : int =
  let walls = construct_walls input in
  let rectangles = ref (input |> construct_rectangles) in
  let first_correct = ref None in
  while Option.is_none !first_correct do
    let rect = List.hd !rectangles in
    if is_rectangle_correct walls rect then first_correct := Some rect
    else rectangles := List.tl !rectangles
  done;
  !first_correct |> Option.get |> compute_area

let read_from_stdin () : vec2 list =
  let arr = ref [] in
  try
    while true do
      arr := (read_line () |> string_of_vec2) :: !arr
    done
  with End_of_file -> !arr

let () = read_from_stdin () |> solve |> Printf.printf "%d\n"
