open Utility

module type Convertable = sig
  type t = {
    sprite : image;
    position : coordinate;
    facing : direction;
  }
end

module type Entity = sig
  type t

  val move : direction -> t -> t
  (**[move direction entity] is the [entity] after it has moved in that
     [direction]*)
end

module Make : functor (Ent : Convertable) -> Entity
