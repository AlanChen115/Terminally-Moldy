open Cs3110_final_project.Level
open Cs3110_final_project.Player
open Terminal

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
let printBoard i =
  let sample =
    display_board (create_board "data/levels/testroom2.csv")
    (* display_board (get_seen_board (create_board "data/levels/testroom2.csv")
       blank_player) *)
  in
  (* while true do *)
  (* ignore (Sys.command "clear"); *)
  List.iter print_endline sample

(* done *)
let rec start i =
  let _ = printBoard 1 in
  let movement = read_line () in
  try move movement (create_player_basic (0, 0)) with invalid_arg -> start 1

let continue i = print_endline "I don't know what to do with this."

(*reads the terminal for choice by the player*)
let rec main_menu option =
  try
    (*currently calls the printboard function*)
    if option = "START" then
      printBoard 1 (*calls the continue function doesn't do anything*)
    else if option = "CONTINUE" then
      continue 1 (*returns a invalid argument and quits the program entirely*)
    else if option = "QUIT" then invalid_arg "QUIT"
    else
      (*tells the user to try again*)
      let _ = print_endline "Try Again" in
      main_menu (read_line ())
  with invalid_arg -> print_endline "Successfully\n\n   quit"

(*prints out the options of the main menu*)
let _ =
  print_endline "\n\nMain Menu\n\n";
  print_endline "START\n";
  print_endline "CONTINUE\n";
  print_endline "QUIT\n\n";
  print_endline "Enter START to start";
  main_menu (String.uppercase_ascii (read_line ()))
