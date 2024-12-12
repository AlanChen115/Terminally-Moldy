open Utilities.Utility
open Projectile

type t

val make_enemy : ?position:coordinate -> ?direction:direction -> int -> t
(**[make_enemy enemy_type] will make the default enemy of type [enemy_type]*)

val move : t -> direction -> t
(**[move direction entity] is the [entity] after it has moved in that
   [direction]*)

val shoot : direction -> t -> projectile
(**[shoot direction entity] is the attack the the [entity] fires in the
   [direction]*)

val get_sprite : t -> image
(**[get_sprite entity] is the sprite of the entity*)

val get_position : t -> coordinate
(**[get_position entity] is the position of the entity*)

val get_range : t -> int
(**[get_range entity] is the range of the entity*)

val take_damage : int -> t -> unit
(**[take_damage damage] is entity that has taken [damage] to its health*)

val get_health : t -> int
(**[get_health enemy] returns the health of the enemy. *)

val get_damage : t -> int
(**[get_damage enemy] returns the damage of the enemy. *)

val mutate : t -> int -> int -> unit
(**[mutate enemy health dmg] updates an enemy when it is merged with another to
   become a stronger mutant enemy. *)

val is_mutant : t -> bool
(**[is_mutant enemy] returns whether or not enemy is a mutant enemy. *)
