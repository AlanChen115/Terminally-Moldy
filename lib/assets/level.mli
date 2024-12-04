open Utilities.Utility
open Entities.Player
open Utilities.Tile

(**Level represents represents the map that the player and enemies exist in
   during a round of the game.*)

type board
(**[board] represents a data type storing all tiles in the map. Each tile is of
   a different type.*)

exception FileNotFound
(**[FileNotFound] will be raised if the corresponding CSV file to create a board
   cannot be found. *)

val create_board : string -> board
(**[create_board] given a string file location, will attempt to create the level
   based on data in that file. *)

val get_tile : coordinate -> board -> Utilities.Tile.t option
(**[get_tile] is the tile at the passed in cord system from board*)

val get_seen_board : board -> Entities.Player.t -> board
(**[get_board board player] Given the position of a player and a board, return a
   sub-board containing all tiles visible to the player.. *)

val move : direction -> Entities.Player.t -> board -> Entities.Player.t
(**[move direction player board] is the [player] such that the player has moved
   in the [direction] passed into the function. If the player is not facing in
   the direction specified by [direction] the player will turn in that
   direction. If the tile the player tries to move to is not vacant, player will
   stay in the same position. Raises [Invalid Argument] if a valid direction
   (UP, DOWN, LEFT RIGHT) is not passed in *)

val has_tile : coordinate -> board -> bool
val find_tile : coordinate -> board -> Utilities.Tile.t
val find_tile_opt : coordinate -> board -> Utilities.Tile.t option
val is_void : board -> coordinate -> bool
val min_tile : board -> coordinate
val max_tile : board -> coordinate
