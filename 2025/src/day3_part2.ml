let digit_to_int c = Stdlib.int_of_char c - Stdlib.int_of_char '0'

let get_largest line start finish =
  let largest = ref start in
  String.iteri
    (fun i c ->
      if i >= start && i < finish then
        if digit_to_int c > digit_to_int line.[!largest] then largest := i)
    line;
  !largest

let rec get_best line list limit prev : char list =
  if limit == 0 then list
  else
    let largest = get_largest line prev (String.length line - limit + 1) in
    let new_list = (largest |> String.get line) :: list in
    get_best line new_list (limit - 1) (largest + 1)

let add_best result line =
  let best =
    int_of_string
      (get_best line [] 12 0 |> List.rev |> List.to_seq |> String.of_seq)
  in
  result := !result + best

let () =
  let result = ref 0 in
  try
    while true do
      read_line () |> add_best result
    done
  with End_of_file -> Printf.printf "%d\n" !result
