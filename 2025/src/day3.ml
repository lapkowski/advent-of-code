let digit_to_int c = Stdlib.int_of_char c - Stdlib.int_of_char '0'

let get_largest line start finish =
  let largest = ref start in
  String.iteri
    (fun i c ->
      if i >= start && i < finish then
        if digit_to_int c > digit_to_int line.[!largest] then largest := i)
    line;
  !largest

let add_best result line =
  let first_pos = get_largest line 0 (String.length line - 1) in
  let secnd_pos = get_largest line (first_pos + 1) (String.length line) in
  let best =
    int_of_string
      ([ line.[first_pos]; line.[secnd_pos] ] |> List.to_seq |> String.of_seq)
  in
  result := !result + best

let () =
  let result = ref 0 in
  try
    while true do
      read_line () |> add_best result
    done
  with End_of_file -> Printf.printf "%d\n" !result
