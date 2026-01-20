let parse_input line =
  let direction = line.[0] in
  let delta = String.sub line 1 ((String.length line)-1) in
  int_of_string delta * (if direction == 'L' then -1 else 1)

let turn_left dial = if (!dial == 0) then dial := 99 else decr dial
let turn_right dial = if (!dial == 99) then dial := 0 else incr dial

let turn_dial dial delta zero_turns =
  let operation = if delta < 0 then turn_left else turn_right in
  let abs_delta = ref (abs delta) in
  while !abs_delta != 0 do
    operation dial;
    if !dial == 0 then incr zero_turns;
    decr abs_delta
  done

let () =
  let dial = ref 50 in
  let result = ref 0 in
  try
    while true do
      let delta = stdin |> input_line |> parse_input in
      turn_dial dial delta result
    done
  with
  | End_of_file -> Printf.printf "%d\n" !result
