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

let rec is_invalid_offseted string size off =
  if String.length string < off + (size * 2) then true
  else if
    String.equal
      (String.sub string off size)
      (String.sub string (off + size) size)
  then is_invalid_offseted string size (off + size)
  else false

let is_invalid_in_parts n part_size =
  let n_str = Int.to_string n in
  if String.length n_str mod part_size != 0 then false
  else is_invalid_offseted n_str part_size 0

let rec is_invalid_iter n part_iter =
  if part_iter <= 0 then false
  else if is_invalid_in_parts n part_iter then true
  else is_invalid_iter n (part_iter - 1)

let is_invalid n = is_invalid_iter n (String.length (Int.to_string n) / 2)

let add_invalid_ids_from start finish result =
  for n = start to finish do
    if is_invalid n then (
      Printf.printf "%d\n" n;
      result := !result + n)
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
