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
val shoot : t -> coordinate -> direction -> projectile
val take_damage : int -> t -> unit
val enemy_types : ?position:coordinate -> ?direction:direction -> unit -> t list
val mutate : t -> int -> int -> unit
val is_mutant : t -> bool
