open Utilities.Utility

type t = {
  sprite : directionalImage;
  position : coordinate;
  facing : direction;
  visionRadius : int;
  mutable health : int;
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

val get_sprite : t -> image
(**[get_sprite] t returns the corresponding sprite based on the way the entity
   is facing. *)
