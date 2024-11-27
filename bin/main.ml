open Cs3110_final_project.Level
open Cs3110_final_project.Player
open Cs3110_final_project.Utility
open Cs3110_final_project.Projectile
open Terminal

exception IncorrectInput
exception Quit
exception Back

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
let print_board brd player print_function =
  let sample =
    display_board ~player brd
    (* display_board (get_seen_board (create_board "data/levels/testroom2.csv")
       blank_player) *)
  in
  (* while true do *)
  ignore (Sys.command "clear");
  List.iter print_function sample

(* done *)

let terminal_width = Size.get_columns ()
let terminal_height = Size.get_rows ()

(* A function that unboxes Some int option, and returns 0 if None is found.*)
let unbox_option = function
  | Some x -> x
  | None -> 0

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
      | 1 -> "data/levels/testroom.csv"
      | 2 -> "data/levels/testroom2.csv"
      | 3 -> "data/levels/testroom3.csv"
      | 4 -> "data/levels/hallofdaedalus.csv"
      | 5 -> "data/levels/truehallofdaedalus.csv"
      | 6 -> "data/levels/thebridge.csv"
      | _ ->
          print_endline "Hmm, invalid choice.";
          Thread.delay 1.0;
          level_select ())

(*This is temporary*)
let spawned = ref 0

(*Starts the game with the player on the correct square idk if we want the
  things in here in here*)
let rec start_game player brd proj_map =
  let _ =
    if !spawned = 0 then spawn_enemy (1, 1) 1;
    spawned := !spawned + 1;
    print_board (get_seen_board brd player) player print_endline;
    print_endline "Please enter W, A, S, D to move";
    print_endline
      "Please enter 'quit' to quit the game or back to return to main menu"
  in
  let movement = String.uppercase_ascii (read_line ()) in
  let newBoard movement =
    match String.uppercase_ascii movement with
    | "W" -> move Up player brd
    | "A" -> move Left player brd
    | "S" -> move Down player brd
    | "D" -> move Right player brd
    | "QUIT" -> raise Quit
    | "BACK" -> raise Back
    | _ -> raise IncorrectInput
  in
  try
    do_projectile_actions proj_map brd;
    do_enemy_actions brd player;
    start_game (newBoard movement) brd proj_map
  with IncorrectInput -> start_game player brd proj_map

(*Whatever continue is supposed to do *)
let continue i = print_endline "I don't know what to do with this"

(* The printing code for the currently-used menu. *)
let print_menu_1 () =
  let _ = Sys.command "clear" in
  print_endline "\n\n";
  print_middle "Main Menu \n\n";
  print_middle "START\n";
  print_middle "CONTINUE\n";
  print_middle "QUIT\n\n";
  print_middle "Enter START to start"

(* The main menu handler code. Prints the main menu and handles game
   starting. *)
let rec main_menu () =
  print_menu_1 ();
  let option = String.uppercase_ascii (read_line ()) in
  try
    (*currently calls the printboard function*)
    if option = "START" then
      start_game
        (create_player_basic (0, 0))
        (create_board (level_select ()))
        (ref create_projectile_map)
      (*calls the continue function doesn't do anything*)
    else if option = "CONTINUE" then
      continue 1 (*returns a invalid argument and quits the program entirely*)
    else if option = "QUIT" then raise Quit
    else
      (* prompts the user to try again. *)
      let _ = print_middle "Unknown input, please try again." in
      Thread.delay 1.0;
      main_menu ()
  with
  | Quit -> print_endline "Successfully quit."
  | Back -> main_menu ()

(* Starts the program. Can choose different driver code in the future once the
   real game is in place. *)
let _ = main_menu ()
