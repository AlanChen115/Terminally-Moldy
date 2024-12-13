open Utilities.Utility
open Entities.Player
open Utilities.Tile
open Entities.Projectile

(**Level represents represents the map that the player and enemies exist in
   during a round of the game.*)

type board
(**[board] represents a data type storing all tiles in the map. .*)

exception FileNotFound of string
(**[FileNotFound] will be raised if the corresponding CSV file to create a board
   cannot be found where string is the file that was attempted. *)

val create_board : string -> board
(**[create_board file] given a string [file] location, will attempt to create
   the level based on data in that file. Raises: File not found if the file
   cannot be found or is not a valid CSV. *)

val get_tile : coordinate -> board -> Utilities.Tile.t option
(**[get_tile coor brd] returns a tile option representing the tile present at a
   certain coordinate in the board. Retunrns None if the mapping does not exist,
   and Some Tile otherwise. *)

val move : direction -> Entities.Player.t -> board -> Entities.Player.t
(**[move direction player board] is the [player] such that the player has moved
   in the [direction] passed into the function. If the player is not facing in
   the direction specified by [direction] the player will turn in that
   direction. If the tile the player tries to move to is not vacant, player will
   stay in the same position. Raises [Invalid Argument] if a valid direction
   (UP, DOWN, LEFT RIGHT) is not passed in *)

val fire_gun :
  Entities.Player.t -> string -> Entities.Player.t * projectile list
(**[fire_gun player gun] is the [player] after a gun, [gun], has fired and with
   a list of projectiles the gun generated. The state of the player's weapon
   will be updated according to how many bullets they have left. The player is
   not allowed to shoot if they have no ammo, but otherwise their bullets left
   will be decremented by 1. *)

val has_tile : coordinate -> board -> bool
(**[has_tile coor brd] returns whether or not there is a tile at [coor] in a
   board [brd]*)

val find_tile : coordinate -> board -> Utilities.Tile.t
(**[find_tile coor bord] returns a tile at a coordinate [coor] in the board
   [brd]. Requires: That there is a tile at this coordinate. *)

val find_tile_opt : coordinate -> board -> Utilities.Tile.t option
(**[find_tile_opt coor brd] returns a tile option at a coordinate [coor] in the
   board [brd]. Returns None if there is no mapping in the board, and Some T
   otherwise*)

val is_void : board -> coordinate -> bool
(**[is_void brd coor] returns whether or not a certain tile is void according to
   [brd]. A tile is void if there is no mapping, or there is a type f type void
   at [coor]*)

val largest_tile : board -> coordinate * Utilities.Tile.t
(**[largest_tile brd] is the tile with the largest coordinate*)
