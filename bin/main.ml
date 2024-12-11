open Game
open Game.Director
open Terminal

exception IncorrectInput
exception Quit
exception Back
exception Done

(* let () = let _ = print_endline
   "__________________________________________________________________________________"
   in let _ = print_endline "| |" in let _ = print_endline "| |" in

   let _ = print_endline "| |" in let _ = print_endline "| |" in

   let _ = print_endline "| |" in let _ = print_endline "| |" in

   let _ = print_endline "| |" in let _ = print_endline "| |" in

   let _ = print_endline "| |" in let _ = print_endline "| |" in

   let _ = print_endline "| |" in let _ = print_endline "| |" in

   let _ = print_endline "| |" in let _ = print_endline "| |" in

   let _ = print_endline "| |" in let _ = print_endline "| |" in

   let _ = print_endline "| |" in let _ = print_endline "| |" in

   let _ = print_endline "| |" in let _ = print_endline "| |" in

   print_endline
   "__________________________________________________________________________________"
   in let _ = Sys.command "clear" in print_endline "We found our clearing\n
   method, lads." *)
let print_board dir print_function =
  let sample =
    Director.display_board dir
    (* display_board (get_seen_board (create_board "data/levels/testroom2.csv")
       blank_player) *)
  in
  (* while true do *)
  ignore (Sys.command "clear");
  List.iter print_function sample

(* done *)

let terminal_width = Size.get_columns ()
let terminal_height = Size.get_rows ()
let min_terminal_width = 90
let min_terminal_height = 32

(* A function that unboxes Some int option, and returns 0 if None is found.*)
let unbox_option = function
  | Some x -> x
  | None -> 0

(** A function that checks whether the terminal view is too small. *)
let invalid_terminal_size () =
  unbox_option terminal_height < min_terminal_height
  || unbox_option terminal_width < min_terminal_width

(* A function which prints the given string centered on the screen. *)
let print_middle str =
  let space_width = guess_printed_width " " in
  let space_number =
    (unbox_option terminal_width - guess_printed_width str) / 2 / space_width
  in
  print_endline (String.make space_number ' ' ^ str)

(* A level selector function. Handles invalid inputs and returns the relative
   filename of a map. *)
let rec level_select () =
  let _ = Sys.command "clear" in
  print_endline
    "Select which map you'd like to play:\n\n\
     1) testroom1\n\n\
     2) testroom2 \n\n\
     3) testroom3 \n\n\
     4) Hall of Daedalus\n\n\
     5) True Hall of Daedalus\n\n\
     6) The Bridge";
  let line = read_line () in
  match int_of_string_opt line with
  | None ->
      print_endline "Please input an integer level selection.";
      Thread.delay 1.0;
      level_select ()
  | Some choice -> (
      match choice with
      | 1 -> ("data/levels/testroom.csv", "testroom1")
      | 2 -> ("data/levels/testroom2.csv", "testroom2")
      | 3 -> ("data/levels/testroom3.csv", "testroom3")
      | 4 -> ("data/levels/hallofdaedalus.csv", "Hall of Daedalus")
      | 5 -> ("data/levels/truehallofdaedalus.csv", "True Hall of Daedalus")
      | 6 -> ("data/levels/thebridge.csv", "The Bridge")
      | _ ->
          print_endline "Hmm, invalid choice.";
          Thread.delay 1.0;
          level_select ())

(**[spawned] is the current number of enemies in the game. *)
let spawn_count = ref 0

(*Starts the game with the player on the correct square idk if we want the
  things in here in here*)
let rec start_game (dir : Director.t) spawn =
  (* if !spawn_count = 0 then spawn_enemy dir (0, 0) 1; spawn_count := 1 +
     !spawn_count; *)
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
        Thread.delay 2.0;
        start_game dir spawn
  in
  Printf.printf "Enemies: %i\nProjectiles: %i\nKilled: %i\nHealth: %i\n"
    (enemy_count dir) (projectile_count dir) (killed_count dir) (health dir);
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

(*Whatever continue is supposed to do *)
let continue i = print_endline "I don't know what to do with this"

(* The printing code for the currently-used menu. *)
let print_menu_1 () =
  ignore (Sys.command "clear");
  print_endline "\n\n";
  print_middle "Main Menu \n\n";
  print_middle "START\n";
  print_middle "QUIT\n\n";
  print_middle "Enter START to start"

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

(* The main menu handler code. Prints the main menu and handles game
   starting. *)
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

(* Starts the program. Can choose different driver code in the future once the
   real game is in place. *)
let _ = main_menu ()
