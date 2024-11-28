open Utility
open Player
open Tile

(**Level represents represents the map that the player and enemies exist in
   during a round of the game.*)

type 'a board
(**['a board] represents a data type storing all tiles in the map. Each tile is
   of a different type.*)

type 'a projectile_map
(**['a projectile_map] represents all projectiles currently stored in the board*)

exception FileNotFound
(**[FileNotFound] will be raised if the corresponding CSV file to create a board
   cannot be found. *)

val create_board : string -> 'a board
(**[create_board] given a string file location, will attempt to create the level
   based on data in that file. *)

val get_tile : coordinate -> 'a board -> Tile.t option
(**[get_tile] is the tile at the passed in cord system from board*)

val get_seen_board : 'a board -> Player.t -> 'a board
(**[get_board board player] Given the position of a player and a board, return a
   sub-board containing all tiles visible to the player.. *)

val display_board : ?player:Player.t -> 'a board -> string list
(**[display_board] given any board (collection of tiles) return a printable
   String List List *)

val move : direction -> Player.t -> 'a board -> Player.t
(**[move direction player board] is the [player] such that the player has moved
   in the [direction] passed into the function. If the player is not facing in
   the direction specified by [direction] the player will turn in that
   direction. If the tile the player tries to move to is not vacant, player will
   stay in the same position. Raises [Invalid Argument] if a valid direction
   (UP, DOWN, LEFT RIGHT) is not passed in *)

val print_bindings : 'a board -> unit
(**[print_bindings brd] prints all coordinate bindings of a board.*)

val spawn_enemy : coordinate -> int -> unit
(**[spawn_enemy coordinate enemy_type] adds an enemy of type [enemy_type] at the
   location [coordinate]*)

val do_enemy_actions : 'a board -> Player.t -> unit
(**[do_enemy_actions board] goes through all enemies and does their actions*)

val do_projectile_actions : 'a projectile_map ref -> 'a board -> unit
(**[do_projectile_actions proj_map] ticks all projectiles in the projectile map
   once. *)

val create_projectile_map : 'a projectile_map ref
(**[create_projectile_map] is a ref to the projectile map. *)
