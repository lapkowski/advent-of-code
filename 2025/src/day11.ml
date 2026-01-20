type graph = (string, string list) Hashtbl.t

let parse_line line =
  let elements = String.split_on_char ':' line in
  ( List.nth elements 0,
    List.nth elements 1
    |> String.split_on_char ' '
    |> List.filter (String.equal String.empty |> Fun.negate) )

let read_from_stdin () =
  let graph : graph = Hashtbl.create 1000 in
  try
    while true do
      let key, value = read_line () |> parse_line in
      Hashtbl.add graph key value
    done
  with End_of_file -> graph

let rec count_paths graph element =
  if String.equal element "out" then 1
  else
  Hashtbl.find graph element
  |> List.map (count_paths graph)
  |> List.fold_left (+) 0

let () =
  read_from_stdin ()
  |> Fun.flip count_paths "you"
  |> Printf.printf "%d\n"
