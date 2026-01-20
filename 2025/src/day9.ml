type vec2 = int * int

let string_of_vec2 (string : string) : vec2 =
  match String.split_on_char ',' string with
  | [ a; b ] -> (int_of_string a, int_of_string b)
  | _ -> raise (Invalid_argument "Invalid puzzle input")

let read_from_stdin () : vec2 list =
  let arr = ref [] in
  try
    while true do
      arr := (read_line () |> string_of_vec2) :: !arr
    done
  with End_of_file -> !arr

let compute_area lhs rhs =
  let x1, y1 = lhs in
  let x2, y2 = rhs in
  (Int.abs (y2 - y1) + 1) * (Int.abs (x2 - x1) + 1)

let find_largest_area list =
  let largest = ref 0 in
  List.iteri
    (fun i x ->
      List.iteri
        (fun j y ->
          if j >= i then
            let area = compute_area x y in
            if area > !largest then largest := area)
        list)
    list;
  !largest

let () = read_from_stdin () |> find_largest_area |> Printf.printf "%d\n"
