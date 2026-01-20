class grid =
  object (self)
    val mutable rolls = ([] : bool list list)
    method get (x : int) (y : int) = List.nth (List.nth rolls y) x

    method remove (x : int) (y : int) : unit = rolls <- List.mapi (fun iy vy -> if iy == y then List.mapi (fun ix vx -> if ix == x then false else vx) vy else vy) rolls

    method parse_grid_line line =
      let parsed = ref [] in
      String.iter (fun c -> parsed := (c == '@') :: !parsed) line;
      parsed := List.rev !parsed;
      !parsed

    method read_from_stdin () =
      try
        while true do
          rolls <- (read_line () |> self#parse_grid_line) :: rolls
        done
      with End_of_file -> rolls <- List.rev rolls

    method maybe_get_offseted (x : int) (y : int) (dx : int) (dy : int) :
        bool option =
      let newx = x + dx in
      let newy = y + dy in
      if
        newy >= 0
        && newy < List.length rolls
        && newx >= 0
        && newx < List.length (List.nth rolls newy)
      then Some (self#get newx newy)
      else None

    method is_accesible (x : int) (y : int) : bool =
      let rolls_in_square = ref (-1) in
      if not (self#get x y) then raise (Invalid_argument "grid#get x y == true");
      for dy = -1 to 1 do
        for dx = -1 to 1 do
          match self#maybe_get_offseted x y dx dy with
          | Some true -> incr rolls_in_square
          | _ -> ()
        done
      done;
      !rolls_in_square < 4

    method solve () : int =
      let result = ref 0 in
      let prevresult = ref 0 in
      while !prevresult != !result || !result == 0 do
        prevresult := !result;
        List.iteri
            (fun y line ->
            List.iteri
                (fun x _ ->
                if self#get x y && self#is_accesible x y then (incr result; self#remove x y))
                line)
            rolls
      done;
      !result
  end

let () =
  let grid = new grid in
  grid#read_from_stdin ();
  Printf.printf "%d\n" (grid#solve ())
