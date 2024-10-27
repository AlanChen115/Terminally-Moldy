open Utility

type t = {
  sprite : image;
  position : coordinate;
  facing : direction;
}

val move : direction -> t -> t
(**[move direction entity] is the [entity] after it has moved in that
   [direction]*)
