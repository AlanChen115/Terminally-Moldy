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

module Make (Ent : Convertable) : Entity = struct
  type t = {
    position : coordinate;
    facing : direction;
  }

  (* Returns the entity moved in the given direction. If not facing in the
     correct direction, turns the entity. Otherwise, changes the postition. *)
  let move dir entity =
    if entity.facing != dir then { entity with facing = dir }
    else
      let new_position =
        match entity.facing with
        | Left -> (fst entity.position - 1, snd entity.position)
        | Right -> (fst entity.position + 1, snd entity.position)
        | Up -> (fst entity.position, snd entity.position + 1)
        | Down -> (fst entity.position, snd entity.position - 1)
      in
      { entity with position = new_position }
end
