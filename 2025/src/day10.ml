type machine = bool list

type configuration = {
  desired : machine;
  buttons : int list list;
  _joltages : int list;
}

let without_first_and_last list =
  List.filteri (fun i _ -> i <> 0 && i <> List.length list - 1) list

let configuration_desired_of_string string =
  let list = ref [] in
  String.iter
    (fun x ->
      match x with
      | '[' -> ()
      | ']' -> ()
      | '.' -> list := false :: !list
      | '#' -> list := true :: !list
      | _ -> raise (Invalid_argument "Invalid puzzle input"))
    string;
  List.rev !list

let number_list_of_string starts_with ends_with string =
  if
    (not @@ String.starts_with ~prefix:starts_with string)
    || (not @@ String.ends_with ~suffix:ends_with string)
  then raise (Invalid_argument "Invalid puzzle input");
  String.sub string 1 (String.length string - 2)
  |> String.split_on_char ',' |> List.map int_of_string

let configuration_joltages_of_string = number_list_of_string "{" "}"
let configuration_buttons_of_string = List.map (number_list_of_string "(" ")")

let configuration_of_string string =
  let split = String.split_on_char ' ' string in
  let desired = List.nth split 0 |> configuration_desired_of_string in
  let joltages =
    List.length split - 1 |> List.nth split |> configuration_joltages_of_string
  in
  let buttons =
    without_first_and_last split |> configuration_buttons_of_string
  in
  { desired; buttons; _joltages = joltages }

let read_from_stdin () =
  let configurations = ref [] in
  try
    while true do
      configurations :=
        (read_line () |> configuration_of_string) :: !configurations
    done
  with End_of_file -> List.rev !configurations

let press_button machine button : machine =
  List.mapi
    (fun i x -> if List.exists (( = ) i) button then not x else x)
    machine

let db_list_doesnt_exist_in others list element =
  (List.map (List.exists (( = ) element)) others |> List.fold_left ( || ) false
  || List.exists (( = ) element) list)
  |> not

let db_list_merge_uniq others list elements =
  List.filter (db_list_doesnt_exist_in others list) elements @ list

let generate_movements base buttons = List.map (press_button base) buttons

let generate_line configuration solution_list =
  let final = ref [] in
  List.nth solution_list 0
  |> List.iter (fun x ->
      final :=
        db_list_merge_uniq solution_list !final
          (generate_movements x configuration.buttons));
  !final

let rec generate_solution_list solution_list configuration =
  match List.nth solution_list 0 |> List.exists ((=) configuration.desired) with
  | true -> solution_list
  | false -> generate_solution_list ((generate_line configuration solution_list) :: solution_list) configuration

let get_solution configuration =
  configuration
  |> generate_solution_list
       [ [ List.init (List.length configuration.desired) (fun _ -> false) ] ]
  |> List.length
  |> Fun.flip (-) 1

let () =
  read_from_stdin ()
  |> List.map get_solution
  |> List.fold_left ( + ) 0
  |> Printf.printf "%d\n"
