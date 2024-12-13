open Game
open Game.Director
open Terminal

exception IncorrectInput
(**[IncorrectInput] is thrown when the user enters in an invalid command. *)

exception Quit
(**[Quit] is thrown then the player quits the game. *)

exception Back
(**[Back] is thrown then the player goes back in the menu. *)

exception Done
(**[Done] is thrown when the game is over. *)

(**[print_board dir print_function] Using [print_function] display the current
   game state to the terminal. *)
let print_board dir print_function =
  let sample = Director.display_board dir in

  ignore (Sys.command "clear");
  List.iter print_function sample

(**[terminal_width] returns the current size of the terminal. *)
let terminal_width = Size.get_columns ()

(**[terminal_height] returns the current height of the terminal. *)
let terminal_height = Size.get_rows ()

(**[min_terminal_width] is the miminum terminal width in order to display the
   game properly. *)
let min_terminal_width = 90

(**[min_terminal_height] is the minimum height in order to display the game
   properly. *)
let min_terminal_height = 33

(** [unbox_option o] unpacks an option [o]. If none, returns a default value of
    0. If some x, returns x. *)
let unbox_option = function
  | Some x -> x
  | None -> 0

(**[invalid_terminal_size ()] returns whether or not the current terminal size
   is big enough to display the HUD properly. *)
let invalid_terminal_size () =
  unbox_option terminal_height < min_terminal_height
  || unbox_option terminal_width < min_terminal_width

(**[print_midle str] prints [str] centered on the screen. *)
let print_middle str =
  let space_width = guess_printed_width " " in
  let space_number =
    (unbox_option terminal_width - guess_printed_width str) / 2 / space_width
  in
  print_endline (String.make space_number ' ' ^ str)

(**[level_select ()] allows the player to select the level they would like to
   play on, and returns the corresponding files. Raises: If the player gives an
   incorrect input, print a friendly message and allow them to try again. *)
let rec level_select () =
  let _ = Sys.command "clear" in
  print_endline
    "Select which map you'd like to play:\n\n\
     1) Hall of Hell\n\
     2) The Bridge\n\
     3) Farm House";
  let line = read_line () in
  match int_of_string_opt line with
  | None ->
      print_endline "Please input an integer level selection.";
      Thread.delay 1.0;
      level_select ()
  | Some choice -> (
      match choice with
      | 1 -> ("data/levels/hallofhell.csv", "Hall of Hell")
      | 2 -> ("data/levels/thebridge.csv", "The Bridge")
      | 3 -> ("data/levels/farmhouse.csv", "Farm House")
      | _ ->
          print_endline "Hmm, invalid choice.";
          Thread.delay 1.0;
          level_select ())

(**[spawn_count] is the current number of enemies in the game. *)
let spawn_count = ref 0

(**[start_game dir spawn] spawns new enemies (using the spawning function
   [spawn] and allows the player to make an action based on the game data in
   [dir].

   The player is allowed to move in the four directions, fire or reload either
   of their weapons.

   Raises: Should the player give an incorrect input, will print a friendly
   message and allow them to try again after a second. *)
let rec start_game (dir : Director.t) spawn =
  spawn dir;
  print_board dir print_endline;
  print_endline
    "\n\
     Please use WASD to move, 1 to fire primary gun or 2 for secondary in \
     direction facing, \n\
     reload 1 and reload 2 to reload primary and secondary respectively, \
     'quit' to quit the \n\
     game, or 'back' to return to the menu.";
  let command = String.uppercase_ascii (read_line ()) in
  let newBoard command =
    match String.uppercase_ascii command with
    | "W" -> move Up dir
    | "A" -> move Left dir
    | "S" -> move Down dir
    | "D" -> move Right dir
    | "1" -> fire_gun dir "Pistol"
    | "2" -> fire_gun dir "Cannon"
    | "RELOAD 1" -> reload_gun dir "Pistol"
    | "RELOAD 2" -> reload_gun dir "Cannon"
    | "QUIT" -> raise Quit
    | "BACK" -> raise Back
    | _ ->
        print_board dir print_endline;
        let _ =
          print_endline
            "\nHmm- didn't recognize that command. Please try again!"
        in
        Thread.delay 1.0;
        start_game dir spawn
  in
  ();
  newBoard command;
  try
    update_gun_states dir;

    do_enemy_actions dir;
    collisions dir;
    do_projectile_actions dir;
    collisions dir;
    update_gun_states dir;
    start_game dir spawn
  with
  | IncorrectInput -> start_game dir spawn
  | Dead k ->
      ignore (Sys.command "clear");
      Printf.printf "\t\tGAME OVER\n\n\t You killed %i enemies" k;
      raise Done

(** [print_menu_1 ()] displays the main menu of the game. *)
let print_menu_1 () =
  ignore (Sys.command "clear");
  print_endline "\n\n";
  print_middle "Main Menu \n\n";
  print_middle "START\n";
  print_middle "QUIT\n\n";
  print_middle "Enter START to start"

(**[terminal_too_small_message ()] prints out a friendly message if the terminal
   is too small. User is forced to restart the program. *)
let terminal_too_small_message () =
  print_endline "Hmm, your terminal view is a bit too small.";
  print_endline
    ("The current view is "
    ^ string_of_int (unbox_option terminal_width)
    ^ " x "
    ^ string_of_int (unbox_option terminal_height)
    ^ ". It'd need to be at least "
    ^ string_of_int min_terminal_width
    ^ " x "
    ^ string_of_int min_terminal_height
    ^ " to properly display everything.");
  print_endline
    "Press enter to close the program. Resize the terminal, and relaunch!";
  let _ = read_line () in
  ()

(** [main_menu ()] simulates the main menu of the game. Allows the player
    whether to start or quit the game. Raises: If the player gives an incorrect
    input, displays a friendly message and allows them to try again. *)
let rec main_menu () =
  if invalid_terminal_size () then terminal_too_small_message ()
  else (
    print_menu_1 ();
    let option = String.uppercase_ascii (read_line ()) in
    try
      (*currently calls the printboard function*)
      if option = "START" then
        let file_path, map_name = level_select () in
        start_game
          (Director.create_director file_path map_name)
          (spawn_enemies ()) (*calls the continue function doesn't do anything*)
      else if option = "QUIT" then raise Quit
      else
        (* prompts the user to try again. *)
        let _ = print_middle "Unknown input, please try again." in
        Thread.delay 1.0;
        main_menu ()
    with
    | Quit -> print_endline "Successfully quit."
    | Back -> main_menu ()
    | Done -> ())

(**Begins the program. *)
let _ = main_menu ()
