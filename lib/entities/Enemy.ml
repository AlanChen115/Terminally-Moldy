open Utilities.Utility
open Projectile

(*type t for all enemies*)
module Enemy = struct
  type t = {
    sprite : image;
    position : coordinate;
    facing : direction;
    mutable health : int;
    damage : int;
    range : int;
  }
end

(*Sample enemy 1*)
module Moss = struct
  include Enemy

  let get_sprite = ("(≧▽≦)", "(≧▽≦)")
  let get_hp = 1
  let get_attack = 1
  let get_range = 0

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
  let get_hp = 1
  let get_attack = 1
  let get_range = 0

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

(*sample ranged enemy*)
module Ranged = struct
  include Enemy

  let get_sprite = ("____O", "__/\\_")
  let get_hp = 1
  let get_attack = 1
  let get_range = 6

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
let make ?(position = (0, 0)) ?(direction = Up) sprite hp attack range =
  { sprite; position; facing = direction; health = hp; damage = attack; range }

(**[enemy_types position direction] is a list of enemies at the given position
   and direction default if they are not given*)
let enemy_types ?(position = (0, 0)) ?(direction = Up) () =
  [
    make ~position ~direction Moss.get_sprite Moss.get_hp Moss.get_attack
      Moss.get_range;
    make ~position ~direction Moss2.get_sprite Moss2.get_hp Moss2.get_attack
      Moss2.get_range;
    make ~position ~direction Ranged.get_sprite Ranged.get_hp Ranged.get_attack
      Ranged.get_range;
  ]

(**[move dir enemy] looks for the move funcion of the [enemy] and executes it
   based on the dir of attempted movement*)
let move enemy dir : t =
  match enemy.sprite with
  | "(≧▽≦)", "(≧▽≦)" -> Moss.move dir enemy
  | "(>▽<)", "(>▽<)" -> Moss2.move dir enemy
  | "____O", "__/\\_" -> Ranged.move dir enemy
  | _ -> failwith "should have all move matched"

(**[shoot enemy position dir] based on the enemy that the funtion is called on
   it creates different projectiles based on the stats of the enemy *)
let shoot enemy position direction =
  match enemy.sprite with
  | "(≧▽≦)", "(≧▽≦)" ->
      Projectile.create_projectile ~position ~velocity:(0, direction)
        ~damage:Moss.get_attack ~lifespan:1 ()
  | "(>▽<)", "(>▽<)" ->
      Projectile.create_projectile ~position ~velocity:(0, direction)
        ~damage:Moss2.get_attack ~lifespan:1 ()
  | "____O", "__/\\_" ->
      Projectile.create_projectile ~position ~velocity:(2, direction)
        ~damage:Ranged.get_attack ~lifespan:3 ()
  | _ -> failwith "should have all move matched"

let take_damage int enemy = enemy.health <- enemy.health - int
