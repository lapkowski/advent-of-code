let read_input () =
  let input = ref [] in
  try
    while true do
      input := read_line () :: !input
    done
  with End_of_file -> String.concat "" !input

let parse_input input =
  List.map
    (fun a ->
      match String.split_on_char '-' a with
      | [ left; right ] -> (int_of_string left, int_of_string right)
      | _ -> raise (Invalid_argument "Input not of structure `left-right`"))
    (String.split_on_char ',' input)

let is_invalid n =
  let n_str = Int.to_string n in
  let half_len = String.length n_str / 2 in
  let left = String.sub n_str 0 half_len in
  let right = String.sub n_str half_len half_len in
  if String.length n_str mod 2 == 1 then false else String.equal left right

let add_invalid_ids_from start finish result =
  for n = start to finish do
    if is_invalid n then result := !result + n
  done

let () =
  let input = parse_input (read_input ()) in
  let result = ref 0 in
  List.iter
    (fun a ->
      let l, r = a in
      add_invalid_ids_from l r result)
    input;
  Printf.printf "%d\n" !result
