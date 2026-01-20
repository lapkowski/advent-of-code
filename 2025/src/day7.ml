let push_if_uniq (list : 'a list) (element : 'a) (cmp : 'a -> 'a -> bool) :
    'a list =
  let result = ref true in
  List.iter (fun x -> if cmp x element then result := false) list;
  if !result then element :: list else list

type diagram_element = Empty | Splitter | Start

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
            | '^' -> Splitter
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

    method parse_beam out line counter beam =
      match List.nth_opt line beam with
      | Some Empty -> out := push_if_uniq !out beam ( == )
      | Some Splitter ->
          incr counter;
          out :=
            push_if_uniq (push_if_uniq !out (beam + 1) ( == )) (beam - 1) ( == )
      | _ -> ()

    method add_start out i element =
      if element == Start then out := push_if_uniq !out i ( == )

    method run_simulation (lines : diagram_element list list) (line_i : int)
        (beams : int list) (counter : int ref) : unit =
      if line_i >= List.length lines then ()
      else
        let new_beams = ref [] in
        let line = List.nth lines line_i in
        List.iter (self#parse_beam new_beams line counter) beams;
        List.iteri (self#add_start new_beams) line;
        self#run_simulation lines (line_i + 1) !new_beams counter

    method solve () =
      let counter = ref 0 in
      self#run_simulation inner 0 [] counter;
      !counter
  end

let () =
  let diagram = new diagram in
  diagram#read_from_stdin ();
  Printf.printf "%d\n" (diagram#solve ())
