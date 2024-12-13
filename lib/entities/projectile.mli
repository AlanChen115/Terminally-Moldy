open Utilities.Utility

type projectile
(** AF: Projectile is a reepresentation of anything shot (from player or enemy)
    and is described as a record with the following descriptive properties:
    [position] is a [coordiante] (in turn an [int] * [int]) of where in space
    the bullet is located;; [velocity] is the [int] * [direction] of how fast
    and where the bullet is travelling respectivly;; [damage] is an [int] for
    the amount of damage the bullet will deal on contact;; [lifespan] is [int]
    amount of tiles the bullet can travel before falling to the ground;;
    [sprite_sheet] is a [direction] * [string] [list] of 4 [direction]s (Up,
    Down, Left, Right in no particular order) and associated sprite as a string
    together in a tuple *)

(**RI: velocity must be [x] * [_] where x >= 0;; there msut be 4 items in sprite
   sheet with each one corresponding to one of the 4 direcitons: (Up, Down,
   Left, Right in no particular order)*)

val create_projectile :
  ?position:coordinate ->
  ?velocity:int * direction ->
  ?damage:int ->
  ?lifespan:int ->
  ?sprite_sheet:(direction * string) list ->
  unit ->
  projectile
(**[create_projectile] is a new projectile based off of position velocity
   daamage lifespan and a sprite sheet, primarily used by guns or enemies that
   create projectiles*)

val tick_projectile : projectile -> projectile
(**[tick_projectile] is a new projectile after moving*)

val get_position : projectile -> coordinate
(**[get_position p] is the projectile [p] position*)

val get_sprite : projectile -> string
(**[get_sprite p] is the projectile [p] sprite*)

val get_damage : projectile -> int
(**[get_damage p] returns the damage of the projectile [p].*)

val get_direction : projectile -> direction
(**[get_direction p] returns the current direction of the projectile.*)

val get_lifespan : projectile -> int
(**[get_lifespan p] returns the current lifespan of the projectile. *)
