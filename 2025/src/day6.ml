type problem_type = Multiplication | Addition
type problem = int list * problem_type

class problems =
  object (self)
    val mutable problems = ([] : problem list)
    method problems () = problems

    method parse_line l =
      String.split_on_char ' ' l
      |> List.filter_map (fun x -> if String.equal x "" then None else Some x)

    method read_from_stdin () : unit =
      let numbers = ref [] in
      while problems == [] do
        let split = read_line () |> self#parse_line in
        try
          let number_line = split |> List.map (fun x -> int_of_string x) in
          if List.is_empty !numbers then
            numbers := List.map (fun x -> x :: []) number_line
          else
            numbers :=
              List.mapi (fun i x -> List.nth number_line i :: x) !numbers
        with Failure _ ->
          let operation_line =
            split
            |> List.map (fun x ->
                if String.equal x "*" then Multiplication else Addition)
          in
          problems <-
            List.mapi (fun i x -> (x, List.nth operation_line i)) !numbers
      done

    method solve_each () : int list =
      let results = ref [] in
      List.iter
        (fun x ->
          let numbers, operation = x in
          let result = ref 0 in
          List.iter
            (fun n ->
              if !result == 0 then result := n
             else result :=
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
