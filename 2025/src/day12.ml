type present = { width : int; height : int; data : bool list }

let rec present_get present x y rotation =
  match rotation with
  | 0 -> List.nth present.data ((y * present.width) + x)
  | 90 -> present_get present y (present.width - 1 - x) 0
  | 180 ->
      present_get present (present.width - 1 - x) (present.height - 1 - y) 0
  | 270 -> present_get present (present.height - 1 - y) x 0
  | _ -> raise (Invalid_argument "Invalid rotation")

let present_get_width present rotation =
  match rotation with
  | 0 -> present.width
  | 90 -> present.height
  | 180 -> present.width
  | 270 -> present.height
  | _ -> raise (Invalid_argument "Invalid rotation")

let present_get_height present rotation =
  match rotation with
  | 0 -> present.height
  | 90 -> present.width
  | 180 -> present.height
  | 270 -> present.width
  | _ -> raise (Invalid_argument "Invalid rotation")

type region = { width : int; height : int; present_count : int list }
type configuration = { presents : present list; regions : region list }

let process_present lines : present =
  let height = List.length lines - 1 in
  let width = List.nth lines 1 |> String.length in
  let data =
    lines
    |> List.rev
    |> List.filteri (fun i _ -> i <> 0)
    |> List.map (fun string ->
        List.init (String.length string) (String.get string))
    |> List.map (List.map (( = ) '#'))
    |> List.flatten
  in
  assert (data |> List.filter Fun.id |> List.length |> ( <> ) 0);
  { height; width; data }

let process_region line : region =
  let split = String.split_on_char ':' line in
  match
    List.nth split 0 |> String.split_on_char 'x' |> List.map int_of_string
  with
  | [ width; height ] ->
      let present_count =
        List.nth split 1 |> String.split_on_char ' '
        |> List.filter (String.equal "" |> Fun.negate)
        |> List.map int_of_string
      in
      { width; height; present_count }
  | _ -> raise (Invalid_argument "Invalid puzzle input")

let read_from_stdin () : configuration =
  let presents = ref [] in
  let regions = ref [] in
  let processed_presents = ref false in
  let present_lines = ref [] in
  try
    while true do
      let line = read_line () in
      if not !processed_presents then begin
        if List.is_empty !present_lines then
          if String.exists (( = ) 'x') line then (
            processed_presents := true;
            regions := [ process_region line ]);

        if String.equal line "" then (
          presents := process_present !present_lines :: !presents;
          present_lines := [])
        else present_lines := line :: !present_lines
      end
      else regions := process_region line :: !regions
    done
  with End_of_file -> { presents = !presents |> List.rev; regions = !regions |> List.rev }

type placement_matrix = bool list list

module PlacementMatrix = struct
  let is_in_bounds w h init_x init_y loc =
    let rel_y, rel_x = loc in
    let x = rel_x + init_x in
    let y = rel_y + init_y in
    (x >= 0 && x < w) && y >= 0 && y < h

  let placement_correct w h (present : present) loc =
    let init_y, init_x, rot = loc in
    List.init (present_get_height present rot) (fun y ->
        List.init (present_get_width present rot) (fun x -> (y, x)))
    |> List.flatten
    |> List.filter (fun loc ->
        let y, x = loc in
        present_get present x y rot)
    |> List.map (is_in_bounds w h init_x init_y)
    |> List.fold_left ( && ) true

  let maybe_get_at_placement (shape : present) placement_x placement_y rot x y =
    let at_shape_x = x - placement_x in
    let at_shape_y = y - placement_y in
    if
      at_shape_x >= 0
      && at_shape_x < present_get_width shape rot
      && at_shape_y >= 0
      && at_shape_y < present_get_height shape rot
    then Some (present_get shape at_shape_x at_shape_y rot)
    else None

  let generate_placement w h shape loc =
    let y, x, rot = loc in
    List.init h (fun y -> List.init w (fun x -> (y, x)))
    |> List.flatten
    |> List.map (fun placement ->
        let listy, listx = placement in
        maybe_get_at_placement shape x y rot listx listy)
    |> List.map (Option.fold ~none:false ~some:Fun.id)

  let generate (w : int) (h : int) (present : present) : placement_matrix =
    List.init (h + (2 * present.height)) (fun y ->
        List.init (w + (2 * present.width)) (fun x ->
            let real_y = y - present.height in
            let real_x = x - present.width in
            [
              (real_y, real_x, 90);
              (real_y, real_x, 180);
              (real_y, real_x, 270);
              (real_y, real_x, 0);
            ]))
    |> List.flatten |> List.flatten
    |> List.filter (placement_correct w h present)
    |> List.map (generate_placement w h present)
end

type 'a pointer = Nil | Cons of 'a ref

module Pointer = struct
  let deref pointer =
    match pointer with
    | Cons x -> !x
    | Nil -> invalid_arg "Tried to dereference a Nil pointer"

  let to_ref pointer =
    match pointer with
    | Cons x -> x
    | Nil -> invalid_arg "Tried to convert a Nil pointer to a reference"

  let iter f pointer = 
    match pointer with
    | Cons x -> f !x
    | Nil -> ()

  let is_cons pointer =
    match pointer with
    | Cons _ -> true
    | Nil -> false
  end

module AlgorithmMatrix = struct
  type node = {
      mutable left : node pointer;
      mutable right : node pointer;
      mutable up : node pointer;
      mutable down : node pointer;
      mutable column : column pointer;
  } and column = {
      node : node ref;
      primary : bool;
  }

  let new_column (prev_node : node pointer) (primary : bool) =
    let node = ref { left = Nil; right = prev_node; up = Nil; down = Nil; column = Nil} in
    let column = ref { node; primary } in
    Pointer.iter (fun x -> x.left <- Cons node) prev_node;
    !node.column <- Cons column;
    column
                                                     
  let empty secondary_column_count primary_column_count =
    let column_count = secondary_column_count + primary_column_count in
    let prev = ref Nil in
    for i=column_count downto 1 do
      let column = new_column !prev (i > secondary_column_count) in
      prev := Cons !column.node
    done;
    !(new_column !prev (secondary_column_count == 0))

  let rec get_last_column column =
    match !(column.node).right with
    | Nil -> column 
    | Cons x -> get_last_column @@ Pointer.deref !x.column

  type direction = Down | Left | Right
  let get_node node = function
    | Down -> node.down
    | Left -> node.left
    | Right -> node.right

  let push_row (algorithm : column) (row : bool list) : unit =
    let current_column = ref (!(algorithm.node).left |> Pointer.to_ref) in
    let current_node = ref Nil in
    let last_node = ref Nil in
    row
    |> List.rev
    |> List.iter (fun x ->
           if x then begin
             let last_in_column = !((!current_column)).up |> Pointer.to_ref in
             let node = ref { right = !current_node; up = Cons last_in_column; down = Nil; left = Nil; column = (!(!(current_column)).column)} in
             if !last_node = Nil then last_node := Cons node;
             !last_in_column.down <- Cons node;
             Pointer.iter (fun x -> x.left <- Cons node) !current_node;
             current_node := Cons node;
             !(!(current_column)).up <- Cons node
             end;
           current_column := (Pointer.to_ref !(!current_column).left));
    Pointer.iter (fun x -> x.right <- !current_node) !last_node

  let generate_id_suffix id width : bool list = List.init width (( = ) id)

  let rec count_primary_columns ?(k = 0) algorithm_node =
    let primary = (algorithm_node.column |> Pointer.deref).primary in
    match get_node algorithm_node Right with
    | Nil -> k
    | Cons x -> count_primary_columns ~k:(if primary then k+1 else k) !x

  let append_id_suffix algorithm id row =
    let primary_column_count = (count_primary_columns !(algorithm.node)) + 1 in
    row @ (generate_id_suffix id primary_column_count)

  let push_placement_matrix algorithm placement id =
    placement
    |> List.map (append_id_suffix algorithm id)
    |> List.iter (push_row algorithm)

  let rec node_iter f direction node =
    match node with
    | Cons x -> (f x; node_iter f direction @@ get_node !x direction)
    | Nil -> ()

  let rec node_iter_right f ?(init = None) node =
    if Option.fold ~none:false ~some:(fun x -> x == (node |> Pointer.deref)) init then ()
    else begin
      let node_ref = node |> Pointer.to_ref in
      f node_ref;
      node_iter_right f ~init:(Some (Option.value init ~default:(!node_ref))) ((!node_ref).right)
    end

  let rec column_find_primary (column : node pointer) =
    match column with
    | Cons x -> if (!(x).column |> Pointer.deref).primary then column else column_find_primary !(x).right
    | Nil -> Nil

  let cover_node (node_to_skip : node ref) (node : node ref) =
    if node_to_skip != node then begin
        Pointer.iter (fun down -> down.up <- !(node).up) !(node).down;
        Pointer.iter (fun up -> up.down <- !(node).down) !(node).up
    end

  let cover_row row = node_iter_right (cover_node row) (Cons row)

  let cover _algorithm column =
    Pointer.iter (fun right -> right.left <- !(column.node).left) !(column.node).right;
    Pointer.iter (fun left -> left.right <- !(column.node).right) !(column.node).left;
    node_iter cover_row Down !(column.node).down

  let uncover_node (node_to_skip : node ref) node =
    if node_to_skip != node then begin
        Pointer.iter (fun down -> down.up <- Cons node) !(node).down;
        Pointer.iter (fun up -> up.down <- Cons node) !(node).up
    end

  let uncover_row row = node_iter_right (uncover_node row) (Cons row)

  let uncover _algorithm column =
    node_iter uncover_row Down !(column.node).down;
    Pointer.iter (fun right -> right.left <- Cons column.node) !(column.node).right;
    Pointer.iter (fun left -> left.right <- Cons column.node) !(column.node).left

  let rec search (algorithm : column) =
    match column_find_primary !(algorithm.node).right with
    | Nil -> true
    | Cons search_column ->
       let current_node = ref (!(search_column).down) in
       let result = ref false in
       cover algorithm ((!search_column).column |> Pointer.deref);
       while (not !result) && Pointer.is_cons !current_node do
         node_iter (fun x -> cover algorithm (!(x).column |> Pointer.deref)) Left !current_node;
         result := search algorithm;
         node_iter (fun x -> uncover algorithm (!(x).column |> Pointer.deref)) Left !current_node;
         current_node := (!current_node |> Pointer.deref).down;
       done;
       uncover algorithm ((!search_column).column |> Pointer.deref);
       !result

  let prepare_last_column_cache algorithm =
    !(algorithm.node).left <- Cons ((get_last_column algorithm).node);
    node_iter (fun x -> !(x).up <- Cons x) Right (Cons algorithm.node)

  let teardown_last_column_cache algorithm =
    node_iter (fun x -> !(x).up <- Nil) Right (Cons algorithm.node);
    !(algorithm.node).left <- Nil

  let generate presents region =
    let algorithm_matrix = empty (region.width * region.height) (List.fold_left (+) 0 region.present_count) in
    let counter = ref 0 in
    prepare_last_column_cache algorithm_matrix;
    presents
    |> List.map (PlacementMatrix.generate region.width region.height)
    |> List.iteri (fun i x ->
           for _=0 to List.nth region.present_count i do
             push_placement_matrix algorithm_matrix x !counter;
             incr counter
           done);
    teardown_last_column_cache algorithm_matrix;
    algorithm_matrix
    
  end

let solve presents region =
  AlgorithmMatrix.generate presents region
  |> AlgorithmMatrix.search

let presents_are_bigger_than_region presents region =
  let present_size =
    presents
    |> List.map (fun y -> y.data |> List.filter Fun.id |> List.length)
    |> List.mapi (fun i x -> x * (List.nth region.present_count i))
    |> List.fold_left (+) 0
  in
  (region.width * region.height) >= present_size

(*
  Yes, I know this filter is doing all of the work, but i wanted to do it that it proves that it's possible.
  The solve function can take a VERY long time (it took around 28 hours on my 2021 thinkpad with the AOC input),
  so if you're just worrying about the AOC puzzle input, just pipe the filtered list into List.length.
*)
let solve_all configuration : int =
  configuration.regions
  |> List.filter (presents_are_bigger_than_region configuration.presents)
  |> List.map (solve configuration.presents)
  |> List.filter Fun.id
  |> List.length

let () = read_from_stdin () |> solve_all |> Printf.printf "%d\n"
