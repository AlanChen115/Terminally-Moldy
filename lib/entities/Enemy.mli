open Utilities.Utility
open Projectile

type t = {
  sprite : image;
  position : coordinate;
  facing : direction;
  mutable health : int;
  mutable damage : int;
  range : int;
  mutable action_timer : int;
  max_timer : int;
  mutable mutant : bool;
}

val move : t -> direction -> t
(**[move enemy dir] is the enemy that has moved in that direction*)

val shoot : t -> coordinate -> direction -> projectile
(**[shoot enemy cord dir] is the projectile that the enemy shoots at [cord] and
   in [dir]*)

val take_damage : int -> t -> unit
(**[take_damage damage enemy] changes the [enemy]'s health to take [damage]
   damage *)

val enemy_types : ?position:coordinate -> ?direction:direction -> unit -> t list
(**[enemy_types cord dir ()] is the enemies that can be created at the [cord]
   and facing [dir]*)

val mutate : t -> int -> int -> unit
(**[mutate enemy other_damage other_health] is the mutant enemy with the health
   and damage from another enemy*)

val is_mutant : t -> bool
(**[is_mutant enemy] is whether the enemy is a mutant*)
