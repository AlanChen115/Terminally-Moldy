open Utility

type t = {
  sprite : directionalImage;
  position : coordinate;
  facing : direction;
  visionRadius : int;
}
(**[t] Is a record containing all internal fields of the player. [sprite] is the
   image used to represent the player. [position] is the current coordinate
   position of the player.

   More fields may be added in the future.*)

val blank_player : t
(**[blank_player] returns a player with all values set to the default value. *)

val create_player_basic :
  ?sprt:directionalImage -> ?direction:direction -> ?vR:int -> coordinate -> t
(**[create_player_basic] creates a new player with sprite and a coordinate, with
   all other fields set to default. A new constructor called create_player may
   be created to account for new fields. *)

val vision_function : t -> int -> int -> bool
(**[vision_function] is the function that determines what tiles are viewable
   from a given orientation from [t] and produces said function*)

val move : direction -> t -> t
(**[move direction player] is the [player] such that the player has moved in the
   [direction] passed into the function. If the player is not facing in the
   direction specified by [direction] the player will turn in that direction.
   Raises [Invalid Argument] if a valid direction (UP, DOWN, LEFT RIGHT) is not
   passed in *)

val seen_board : t -> coordinate list list
(**[seen_board t] is the list of all coordinates within the player's vision
   list.

   Does return coordinates that are not in the map to be filtered externally. *)

val get_sprite : t -> image
(**[get_sprite] t returns the corresponding sprite based on the way the entity
   is facing. *)
