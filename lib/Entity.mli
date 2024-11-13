open Utility

type t

val make_enemy : ?position:coordinate -> ?direction:direction -> int -> t

val move : direction -> t -> t
(**[move direction entity] is the [entity] after it has moved in that
   [direction]*)

val get_sprite : t -> image
val get_position : t -> coordinate
