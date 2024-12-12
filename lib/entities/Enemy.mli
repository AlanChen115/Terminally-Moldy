open Utilities.Utility
open Projectile

type t = {
  sprite : image;
  position : coordinate;
  facing : direction;
  mutable health : int;
  damage : int;
  range : int;
  mutable action_timer : int;
  max_timer : int;
}

val move : t -> direction -> t
val shoot : t -> coordinate -> direction -> projectile
val take_damage : int -> t -> unit
val enemy_types : ?position:coordinate -> ?direction:direction -> unit -> t list
