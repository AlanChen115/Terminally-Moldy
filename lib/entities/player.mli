open Utilities.Utility
open Gun

type t = {
  sprite : directionalImage;
  position : coordinate;
  facing : direction;
  visionRadius : int;
  hand_gun : Pistol.t;
  secondary : Cannon.t;
  mutable health : int;
  mutable kill_streak : int;
  last_fired_weapon : int;
}
(** Abstraction Function:
[t] Is a record containing all internal fields of the player. 
[sprite] is the image used to represent the player based on the current direction they are facing. 
 [position] is the current coordinate position of the player.
 [facing] is the direction the player is curently facing.
 [visionRadius] is how far the player can see in each direction.
 [hand_gun] is the player's pistol.
 [secondary] is the player's alternate weapon.
 [health] is the player's current HP
 [kill_streak] is the number of enemies the player has killed since taking damage. 
 [last_fired_weapon] is an integer code indicating which weapon they used last. 1 for handgun, 2 for secondary. 

*)
(**Representation Invariant: The current [position] of the player must be a mapping in the 
corresponding Level.board. 
[VisionRadius] must not be negative. 
[kill_streak] must not be negative. 
[last_fired_weapon] must be 1 or 2. *)

val max_player_health : int
(** [max_player_health] returns the maximum/starting player health. *)

val blank_player : t
(**[blank_player] returns a player with all values set to the default values. *)

val create_player_basic :
  ?sprt:directionalImage -> ?direction:direction -> ?vR:int -> coordinate -> t
(**[create_player_basic] creates a new player with sprite and a coordinate, with
   all other fields set to default. A new constructor called create_player may
   be created to account for new fields. *)

val move_player : t -> ?direction:direction -> coordinate -> t
(**[move_player] moves a given player [t] to the coordinate with all other
   fields maintained constant, but may rotate if desired*)

val get_sprite : t -> image
(**[get_sprite] t returns the corresponding sprite based on the way the entity
   is facing. *)
