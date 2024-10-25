open Utility
open Player
open Tile

(**Level represents represents the map that the player and enemies exist in
   during a round of the game.*)

type 'a board
(**['a board] represents a data type storing all tiles in the map. Each tile is
   of a different type.*)

exception FileNotFound
(**[FileNotFound] will be raised if the corresponding CSV file to create a board
   cannot be found. *)

val create_board : string -> 'a board
(**[create_board] given a string file location, will attempt to create the level
   based on data in that file. *)

val get_seen_board : 'a board -> Player.t -> Tile.t list list
(**[display_board board player] Given the position of a player, return a list
   list of tiles that should be printed out. These are the tiles in the player's
   vision. *)

val display_board : 'a board -> Tile.t list list
(**[display_board board] should never be used. You never print out the entire
   board. *)
