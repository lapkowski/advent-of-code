type graph = (string, string list) Hashtbl.t

let parse_line line =
  let elements = String.split_on_char ':' line in
  ( List.nth elements 0,
    List.nth elements 1 |> String.split_on_char ' '
    |> List.filter (String.equal String.empty |> Fun.negate) )

let read_from_stdin () =
  let graph : graph = Hashtbl.create 1000 in
  try
    while true do
      let key, value = read_line () |> parse_line in
      Hashtbl.add graph key value
    done
  with End_of_file -> graph

let rec count_paths cache seen_dac seen_fft graph element =
  if String.equal element "out" then if seen_dac && seen_fft then 1 else 0
  else
    let new_seen_dac = seen_dac || String.equal element "dac" in
    let new_seen_fft = seen_fft || String.equal element "fft" in
    match Hashtbl.find_opt cache (element, new_seen_dac, new_seen_fft) with
    | Some x -> x
    | None ->
        let result =
          Hashtbl.find graph element
          |> List.map (count_paths cache new_seen_dac new_seen_fft graph)
          |> List.fold_left ( + ) 0
        in
        Hashtbl.add cache (element, new_seen_dac, new_seen_fft) result;
        result

let solve graph =
  count_paths
    (Hashtbl.create (Hashtbl.length graph * 3))
    false false graph "svr"

let () = read_from_stdin () |> solve |> Printf.printf "%d\n"
