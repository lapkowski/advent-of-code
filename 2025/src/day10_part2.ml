type configuration = {
  _lights : bool list;
  buttons : int list list;
  joltages : int list;
}

let without_first_and_last list =
  List.filteri (fun i _ -> i <> 0 && i <> List.length list - 1) list

let configuration_lights_of_string string =
  let list = ref [] in
  String.iter
    (fun x ->
      match x with
      | '[' -> ()
      | ']' -> ()
      | '.' -> list := false :: !list
      | '#' -> list := true :: !list
      | _ -> raise (Invalid_argument "Invalid puzzle input"))
    string;
  List.rev !list

let number_list_of_string starts_with ends_with string =
  if
    (not @@ String.starts_with ~prefix:starts_with string)
    || (not @@ String.ends_with ~suffix:ends_with string)
  then raise (Invalid_argument "Invalid puzzle input");
  String.sub string 1 (String.length string - 2)
  |> String.split_on_char ',' |> List.map int_of_string

let configuration_joltages_of_string = number_list_of_string "{" "}"
let configuration_buttons_of_string = List.map (number_list_of_string "(" ")")

let configuration_of_string string =
  let split = String.split_on_char ' ' string in
  let _lights = List.nth split 0 |> configuration_lights_of_string in
  let joltages =
    List.length split - 1 |> List.nth split |> configuration_joltages_of_string
  in
  let buttons =
    without_first_and_last split |> configuration_buttons_of_string
  in
  { _lights; buttons; joltages }

let read_from_stdin () =
  let configurations = ref [] in
  try
    while true do
      configurations :=
        (read_line () |> configuration_of_string) :: !configurations
    done
  with End_of_file -> List.rev !configurations

type matrix = { matrix : int list; arguments : int list; width : int }

let construct_matrix configuration =
  let n_buttons = List.length configuration.buttons in
  let n_groups = List.length configuration.joltages in
  {
    matrix =
      List.init (n_buttons * n_groups) (fun i ->
          let group = i / n_buttons in
          let button = List.nth configuration.buttons (i mod n_buttons) in
          if List.exists (( = ) group) button then 1 else 0);
    arguments = configuration.joltages;
    width = n_buttons;
  }

let matrix_get_opt matrix y x =
  if x >= matrix.width then None
  else List.nth_opt matrix.matrix ((matrix.width * y) + x)

let matrix_get matrix y x = matrix_get_opt matrix y x |> Option.get

let matrix_swap matrix y1 y2 =
  {
    matrix =
      List.mapi
        (fun i value ->
          let x = i mod matrix.width in
          let y = i / matrix.width in
          if y1 = y then matrix_get matrix y2 x
          else if y2 = y then matrix_get matrix y1 x
          else value)
        matrix.matrix;
    arguments =
      List.mapi
        (fun i value ->
          if i = y2 then List.nth matrix.arguments y1
          else if i = y1 then List.nth matrix.arguments y2
          else value)
        matrix.arguments;
    width = matrix.width;
  }

let matrix_subtract matrix subtrahend_i minuend_i : matrix =
  {
    matrix =
      List.mapi
        (fun i value ->
          let x = i mod matrix.width in
          let y = i / matrix.width in
          if y = minuend_i then value - matrix_get matrix subtrahend_i x
          else value)
        matrix.matrix;
    arguments =
      List.mapi
        (fun i value ->
          if i = minuend_i then value - List.nth matrix.arguments subtrahend_i
          else value)
        matrix.arguments;
    width = matrix.width;
  }

let matrix_multiply_row matrix row_i (constant : int) =
  {
    matrix =
      List.mapi
        (fun i value ->
          if i / matrix.width = row_i then value * constant else value)
        matrix.matrix;
    arguments =
      List.mapi
        (fun i value -> if i = row_i then value * constant else value)
        matrix.arguments;
    width = matrix.width;
  }

let rec find_next_y_where f matrix y x =
  match matrix_get_opt matrix y x with
  | Some n when f n -> Some y
  | Some _ -> find_next_y_where f matrix (y + 1) x
  | None -> None

let rec to_ref pivot_y pivot_x matrix =
  match matrix_get_opt matrix pivot_y pivot_x with
  | None -> matrix
  | Some 0 -> (
      match find_next_y_where (( <> ) 0) matrix pivot_y pivot_x with
      | Some y -> to_ref pivot_y pivot_x (matrix_swap matrix pivot_y y)
      | None -> to_ref pivot_y (pivot_x + 1) matrix)
  | Some value -> (
      match find_next_y_where (( <> ) 0) matrix (pivot_y + 1) pivot_x with
      | Some y ->
          to_ref pivot_y pivot_x
            (matrix_subtract
               (matrix_multiply_row
                  (matrix_multiply_row matrix pivot_y
                     (matrix_get matrix y pivot_x))
                  y value)
               pivot_y y)
      | None -> to_ref (pivot_y + 1) (pivot_x + 1) matrix)

let rec get_pivot_variables y x list matrix =
  match matrix_get_opt matrix y x with
  | Some 0 -> get_pivot_variables y (x + 1) list matrix
  | Some _ -> get_pivot_variables (y + 1) (x + 1) (x :: list) matrix
  | None -> list

let get_iteration_ranges configuration matrix =
  matrix |> get_pivot_variables 0 0 [] |> Fun.flip List.mem |> Fun.negate
  |> Fun.flip List.map (List.init (List.length configuration.buttons) Fun.id)
  |> List.mapi (fun i x ->
      if x then Some (List.nth configuration.buttons i) else None)
  |> List.map @@ Option.map @@ List.map @@ List.nth configuration.joltages
  |> List.map @@ Option.map @@ List.fold_left min Int.max_int

let rec iteration_ranges_to_posibilities i ranges =
  if i + 1 = List.length ranges then
    match List.nth ranges i with
    | Some x -> List.init (x + 1) (fun y -> [ Some y ])
    | None -> [ [ None ] ]
  else
    match List.nth ranges i with
    | Some x ->
        iteration_ranges_to_posibilities (i + 1) ranges
        |> List.map (fun iteration ->
            List.init (x + 1) (fun y -> [ Some y ] @ iteration))
        |> List.flatten
    | None ->
        iteration_ranges_to_posibilities (i + 1) ranges
        |> List.map (fun iteration -> [ None ] @ iteration)

let matrix_without_last_row matrix =
  {
    matrix =
      List.filteri
        (fun i _ -> i < List.length matrix.matrix - matrix.width)
        matrix.matrix;
    arguments = matrix.arguments;
    width = matrix.width;
  }

let matrix_get_last_row matrix =
  ( List.nth matrix.arguments ((List.length matrix.matrix / matrix.width) - 1),
    List.filteri
      (fun i _ -> i >= List.length matrix.matrix - matrix.width)
      matrix.matrix )

let solve_matrix_row (solve_vector : int option list) (row : int * int list) :
    int option list =
  let argument, elements = row in
  match List.find_index (( <> ) 0) elements with
  | None -> solve_vector
  | Some pivot_index ->
      let pivot_value = List.nth elements pivot_index in
      let free_multipliers =
        List.mapi (fun i x -> if i = pivot_index then 0 else x) elements
      in
      let products =
        List.mapi
          (fun i x ->
            if x <> 0 then x * (List.nth solve_vector i |> Option.get) else x)
          free_multipliers
      in
      let product_sum = List.fold_left ( + ) 0 products in
      let result =
        if (argument - product_sum) mod pivot_value <> 0 then -1
        else (argument - product_sum) / pivot_value
      in
      List.mapi
        (fun i x -> if i = pivot_index then Some result else x)
        solve_vector

let rec solve_matrix matrix solve_vector =
  if List.length matrix.matrix = 0 then solve_vector
  else
    solve_matrix
      (matrix_without_last_row matrix)
      (matrix_get_last_row matrix |> solve_matrix_row solve_vector)

let find_best configuration matrix =
  matrix
  |> get_iteration_ranges configuration
  |> iteration_ranges_to_posibilities 0
  |> List.map (solve_matrix matrix)
  |> List.map (List.map Option.get)
  |> List.filter (List.exists (( > ) 0) |> Fun.negate)
  |> List.map (List.fold_left ( + ) 0)
  |> List.sort compare
  |> Fun.flip List.nth 0


let get_solution configuration =
  configuration |> construct_matrix |> to_ref 0 0 |> find_best configuration

let () =
  read_from_stdin ()
  |> List.map get_solution
  |> List.fold_left ( + ) 0
  |> Printf.printf "%d\n"
