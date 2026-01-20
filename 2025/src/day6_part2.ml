type problem_type = Multiplication | Addition
type problem = int list * problem_type

let char_to_number c =
  let num = int_of_char c in
  if num >= int_of_char '0' && num <= int_of_char '9' then
    Some (num - int_of_char '0')
  else None

class problems =
  object (self)
    val mutable problems = ([] : problem list)

    method read_all_to_string () =
      let strings = ref [] in
      try
        while true do
          strings := read_line () :: !strings
        done
      with End_of_file -> List.rev !strings

    method signal_end (list : string list) (offset : int) : bool =
      if offset >= String.length (List.nth list 0) then true
      else 
        let result = ref true in
        List.iter (fun x -> if x.[offset] != ' ' then result := false) list;
        !result

    method read_problems (list : string list) (initial_offset : int)
        (result : problem list) : problem list =
      if initial_offset >= String.length (List.nth list 0) then
        List.rev result
      else
        let numbers = ref [] in
        let operation =
          if (List.nth list (List.length list - 1)).[initial_offset] == '*' then
            Multiplication
          else Addition
        in
        let offset = ref initial_offset in
        while not (self#signal_end list !offset) do
          let num = ref 0 in
          List.iteri
            (fun i x ->
              if i != List.length list - 1 then
                match char_to_number x.[!offset] with
                | Some n -> num := (!num * 10) + n
                | None -> ())
            list;
          numbers := !num :: !numbers;
          incr offset;
        done;
        incr offset;
        self#read_problems list !offset ((!numbers, operation) :: result)

    method read_from_stdin () : unit =
      problems <- self#read_problems (self#read_all_to_string ()) 0 []

    method solve_each () : int list =
      let results = ref [] in
      List.iter
        (fun x ->
          let numbers, operation = x in
          let result = ref 0 in
          List.iter
            (fun n ->
              if !result == 0 then result := n
              else
                result :=
                  match operation with
                  | Multiplication -> !result * n
                  | Addition -> !result + n)
            numbers;
          results := !result :: !results)
        problems;
      !results

    method solve () : int =
      let result = ref 0 in
      List.iter (fun x -> result := !result + x) (self#solve_each ());
      !result
  end

let () =
  let problems = new problems in
  problems#read_from_stdin ();
  Printf.printf "%d\n" (problems#solve ())
