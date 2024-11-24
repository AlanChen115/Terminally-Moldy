open Utility

(*type t for all enemies*)
module Enemy = struct
  type t = {
    sprite : image;
    position : coordinate;
    facing : direction;
  }
end

(*Sample enemy 1*)
module Moss = struct
  include Enemy

  let get_sprite = ("(≧▽≦)", "(≧▽≦)")

  (*the move function for the enemy*)
  let move dir (entity : t) =
    let new_position =
      match dir with
      | Left -> (fst entity.position - 1, snd entity.position)
      | Right -> (fst entity.position + 1, snd entity.position)
      | Up -> (fst entity.position, snd entity.position + 1)
      | Down -> (fst entity.position, snd entity.position - 1)
    in
    { entity with position = new_position }
end

(*sample enemy 2*)
module Moss2 = struct
  include Enemy

  let get_sprite = ("(>▽<)", "(>▽<)")

  let move dir (entity : t) =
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

include Enemy

(**[make position direction sprite] given an image of a enemy makes an enemy at
   specified direction and position if not specified will use default values*)
let make ?(position = (0, 0)) ?(direction = Up) sprite =
  { sprite; position; facing = direction }

(**[enemy_types position direction] is a list of enemies at the given position
   and direction default if they are not given*)
let enemy_types ?(position = (0, 0)) ?(direction = Up) () =
  [
    make ~position ~direction Moss.get_sprite;
    make ~position ~direction Moss2.get_sprite;
  ]

(**[move enemy dir] looks for the move funcion of the [enemy] and executes it
   based on the dir of attempted movement*)
let move enemy dir : t =
  match enemy.sprite with
  | "(≧▽≦)", "(≧▽≦)" -> Moss.move dir enemy
  | "(>▽<)", "(>▽<)" -> Moss2.move dir enemy
  | _ -> failwith "should have all move matched"
