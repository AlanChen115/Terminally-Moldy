open Cs3110_final_project.Level
open Cs3110_final_project.Player
open Cs3110_final_project.Utility
open Terminal

exception IncorrectInput
exception Quit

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
let printBoard print_function =
  let sample =
    display_board (create_board "data/levels/testroom.csv")
    (* display_board (get_seen_board (create_board "data/levels/testroom2.csv")
       blank_player) *)
  in
  (* while true do *)
  (* ignore (Sys.command "clear"); *)
  List.iter print_function sample

(* done *)

let terminal_width = Size.get_columns ()
let terminal_height = Size.get_rows ()

let unbox_option = function
  | Some x -> x
  | None -> 0

let print_middle str =
  let space_width = guess_printed_width " " in
  let space_number =
    ref
      ((unbox_option terminal_width - guess_printed_width str) / 2 / space_width)
  in
  while !space_number > 0 do
    print_string " ";
    space_number := !space_number - 1
  done;
  print_endline str

(*Starts the game with the player on the correct square idk if we want the
  things in here in here*)
let rec start_game player =
  let brd = create_board "data/levels/hallofdaedalus.csv" in
  let _ =
    display_seen_board brd player;
    print_endline "Please enter W,A,S,D to move"
  in
  let movement = String.uppercase_ascii (read_line ()) in
  let newBoard movement =
    match String.uppercase_ascii movement with
    | "W" -> move Up player brd
    | "A" -> move Left player brd
    | "S" -> move Down player brd
    | "D" -> move Right player brd
    | _ -> raise IncorrectInput
  in
  print_endline "movement done";
  start_game (newBoard movement)

(*Whatever continue is supposed to do *)
let continue i = print_endline "I don't know what to do with this"

(*reads the terminal for choice by the player*)
let rec main_menu option =
  try
    (*currently calls the printboard function*)
    if option = "START" then start_game (create_player_basic (0, 0))
      (*calls the continue function doesn't do anything*)
    else if option = "CONTINUE" then
      continue 1 (*returns a invalid argument and quits the program entirely*)
    else if option = "QUIT" then raise Quit
    else
      (*tells the user to try again*)
      let _ = print_middle "Try Again" in
      main_menu (read_line ())
  with Quit -> print_endline "Successfully   quit"

(*prints out the options of the main menu*)
let _ =
  print_endline "\n\n";
  print_middle "Main Menu \n\n";
  print_middle "START\n";
  print_middle "CONTINUE\n";
  print_middle "QUIT\n\n";
  print_middle "Enter START to start";
  main_menu (String.uppercase_ascii (read_line ()))
