type range = int * int

let count_range (range : range) : int =
  let l, r = range in
  r - l + 1

let merge_ranges (lhs : range) (rhs : range) : range option =
  let ll, lr = lhs in
  let rl, rr = rhs in
  if ll == rl && lr == rr then Some lhs
  else if ll >= rl && lr <= rr then Some rhs
  else if rl >= ll && rr <= lr then Some lhs
  else if rl >= ll && rl <= lr then Some (ll, rr)
  else if ll >= rl && ll <= rr then Some (rl, lr)
  else None

let map_merged_list (merged : range ref) (from_i : int) (processed_marks : bool list) (i : int)
    (rhs : range) : bool =
  if i > from_i && (List.nth processed_marks i) then
    match merge_ranges !merged rhs with
    | None -> true
    | Some new_merged ->
        merged := new_merged;
        false
  else false

let construct_uniq_range_list (l : range list) : range list =
  let list = ref [] in
  let newl = ref (List.map (fun _ -> true) l) in
  List.iteri
    (fun i r ->
        if List.nth !newl i then
        let merged = ref r in
        newl := List.mapi (map_merged_list merged i !newl) l;
        list := !merged :: !list)
    l;
  !list

let range_of_string str : range =
  match String.split_on_char '-' str with
  | [ left; right ] -> (int_of_string left, int_of_string right)
  | _ ->
      Printf.printf "%s\n" str;
      raise (Invalid_argument "Range not of structure `left-right`")

class inventory =
  object (self)
    val mutable fresh = ([] : range list)

    method read_fresh (arr : range list) =
      let line = read_line () in
      if String.equal line "" then arr
      else self#read_fresh (range_of_string line :: arr)

    method read_items =
      try
        while true do
          ignore (read_line ())
        done
      with End_of_file -> ()

    method read_from_stdin () = fresh <- List.rev (self#read_fresh [])

    method solve () =
      let fresh_list = ref (construct_uniq_range_list fresh) in
      let new_list = ref (construct_uniq_range_list !fresh_list) in
      let result = ref 0 in

      while List.length !fresh_list != List.length !new_list do
        fresh_list := !new_list;
        new_list := (construct_uniq_range_list !fresh_list)
      done;

      List.iter
        (fun range ->
          result := !result + count_range range)
        !fresh_list;
      !result
  end

let () =
  let inventory = new inventory in
  inventory#read_from_stdin ();
  Printf.printf "%d\n" (inventory#solve ())
