open Utilities.Utility

type projectile

val create_projectile :
  ?position:coordinate ->
  ?velocity:int * direction ->
  ?damage:int ->
  ?lifespan:int ->
  ?sprite_sheet:(direction * string) list ->
  unit ->
  projectile
(**[create_projectile] is a new projectile based off of position velocity
   adamage lifespawn and a sprite sheet, primarily used by guns or enemies that
   create projectiles*)

val tick_projectile : projectile -> projectile
(**[tick_projectile] is a new projectile after one turn of 'action' be it
   movement or damage (not yet implemented damage)*)

val get_position : projectile -> coordinate
(**[get_position] is the bullet position*)

val get_sprite : projectile -> string
(**[get_sprite] is the bullet sprite*)

val get_damage : projectile -> int
(**[get_damage p] returns the damage of the projectile [p].*)

val get_direction : projectile -> direction
(**[get_direction p] returns the current direction of the projectile.*)

val get_lifespan : projectile -> int
(**[get_lifespan p] returns the current lifespan of the projectile. *)
