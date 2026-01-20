type vec3 = int * int * int

let vec3_of_string (s : string) : vec3 =
  match String.split_on_char ',' s with
  | [ a; b; c ] -> (int_of_string a, int_of_string b, int_of_string c)
  | _ -> raise (Invalid_argument "Invalid puzzle input")

let vec3_distance (lhs : vec3) (rhs : vec3) : float =
  let x1, y1, z1 = lhs in
  let x2, y2, z2 = rhs in
  let d = fun x y -> (x - y) * (x - y) in
  Float.sqrt (Float.of_int (d x1 x2 + d y1 y2 + d z1 z2))

type edge = { distance : float; lhs : vec3; rhs : vec3 }

class boxes =
  object (self)
    val mutable boxes = ([] : vec3 list)
    val mutable edges = ([] : edge list)
    val mutable circuts = ([] : vec3 list list)

    method read_from_stdin () =
      try
        while true do
          boxes <- (read_line () |> vec3_of_string) :: boxes
        done
      with End_of_file -> ()

    method calculate_edges () =
      List.iteri
        (fun i left ->
          List.iteri
            (fun j right ->
              if i > j then
                edges <-
                  {
                    distance = vec3_distance left right;
                    lhs = left;
                    rhs = right;
                  }
                  :: edges)
            boxes)
        boxes

    method choose_edges () =
      edges <-
        edges
        |> List.sort (fun x y -> compare x.distance y.distance)
        |> List.take 1000

    method find_to_merge (box : vec3) : int =
      circuts
      |> List.find_index (List.exists ((=) box))
      |> Option.get

    method merge_circuts_by_edge (edge : edge) : unit =
      let left_i = self#find_to_merge edge.lhs in
      let right_i = self#find_to_merge edge.rhs in
      if left_i <> right_i then
      circuts <-
        circuts
        |> List.mapi (fun i x -> if i = left_i then x @ List.nth circuts right_i else x)
        |> List.filteri (fun i _ -> i <> right_i)

    method solve () =
      self#calculate_edges ();
      self#choose_edges ();

      circuts <- List.map (fun x -> [ x ]) boxes;

      edges
      |> List.take 1000
      |> List.iter self#merge_circuts_by_edge;

      circuts <- List.sort List.compare_lengths circuts |> List.rev;

      let circut_size = fun x -> List.nth circuts x |> List.length in
      circut_size 0 * circut_size 1 * circut_size 2
  end

let () =
  let boxes = new boxes in
  boxes#read_from_stdin ();
  Printf.printf "%d\n" (boxes#solve ())
