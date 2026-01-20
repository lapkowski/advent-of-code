type diagram_element = Empty | Splitter of int | Start

class diagram =
  object (self)
    val mutable inner = ([] : diagram_element list list)

    method parse_line line =
      let out = ref [] in
      String.iter
        (fun x ->
          let element =
            match x with
            | '.' -> Empty
            | '^' -> Splitter 0
            | 'S' -> Start
            | _ -> raise (Invalid_argument "Invalid puzzle input")
          in
          out := element :: !out)
        line;
      !out

    method read_from_stdin () =
      try
        while true do
          inner <- (read_line () |> self#parse_line) :: inner
        done
      with End_of_file -> inner <- List.rev inner

    method get x y = List.nth (List.nth inner y) x

    method replace x y v =
      inner <-
        List.mapi
          (fun curr_y line ->
            if curr_y == y then
              List.mapi
                (fun curr_x oldv -> if curr_x == x then v else oldv)
                line
            else line)
          inner

    method spawn_beam (x : int) (y : int) : int =
      if y >= List.length (List.nth inner 0) then 1
      else
        match self#get x y with
        | Splitter n -> n
        | _ -> self#spawn_beam x (y + 1)

    method calculate_splitter x y =
      let left_beam = self#spawn_beam (x - 1) (y + 1) in
      let right_beam = self#spawn_beam (x + 1) (y + 1) in
      Splitter (left_beam + right_beam)

    method calculate_splitters_for_line (reversed_y : int) (line : diagram_element list) : unit =
      let y = (List.length inner) - reversed_y - 1 in
      List.iteri
        (fun x v ->
          match v with Splitter 0 -> self#replace x y (self#calculate_splitter x y) | _ -> ())
        line

    method calculate_splitters () =
      List.iteri self#calculate_splitters_for_line (List.rev inner);

    method find_start_position () =
      match List.nth inner 0 |> List.find_index (fun x -> x == Start) with
      | None -> raise (Invalid_argument "No start position in line 0")
      | Some x -> x

    method solve () =
      self#calculate_splitters ();
      self#spawn_beam (self#find_start_position ()) 0
  end

let () =
  let diagram = new diagram in
  diagram#read_from_stdin ();
  Printf.printf "%d\n" (diagram#solve ())
