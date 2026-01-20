type range = int * int

let in_range n range =
  let l, r = range in
  n >= l && n <= r

let range_of_string str : range =
  match String.split_on_char '-' str with
  | [ left; right ] -> (int_of_string left, int_of_string right)
  | _ ->
      Printf.printf "%s\n" str;
      raise (Invalid_argument "Range not of structure `left-right`")

class inventory =
  object (self)
    val mutable fresh = ([] : range list)
    val mutable items = ([] : int list)

    method read_fresh (arr : range list) =
      let line = read_line () in
      if String.equal line "" then arr
      else self#read_fresh (range_of_string line :: arr)

    method read_items (arr : int list) =
      try self#read_items (int_of_string (read_line ()) :: arr)
      with End_of_file -> arr

    method read_from_stdin () =
      fresh <- List.rev (self#read_fresh []);
      items <- List.rev (self#read_items [])

    method is_fresh id =
      let result = ref false in
      List.iter (fun range -> result := !result || in_range id range) fresh;
      !result

    method solve () =
      let fresh = ref 0 in
      List.iter (fun item -> if self#is_fresh item then incr fresh) items;
      !fresh
  end

let () =
  let inventory = new inventory in
  inventory#read_from_stdin ();
  Printf.printf "%d\n" (inventory#solve ())
