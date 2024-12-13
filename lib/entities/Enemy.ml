open Utilities.Utility
open Projectile

(*type t for all enemies*)
module Enemy = struct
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
  (** AF: Enemy is the record type with: an [image] representing the enemy's
      sprite [coordinate] representing its current position [facing]
      representing the direction it is currently facing. [health] representing
      the enemy's HP [damage] representing how much damage the enemy deals
      [range] indicating how far the enemy's projectiles travel [action_timer]
      indicating how long until the enemy moves again [max_timer] indicating how
      long between each movement [mutant] indicating whether or not the enemy is
      a mutant enemy.

      RI: all int values (health, damage, range, action_timer, max_timer) are
      not negative, facing is a valid direction*)

  let get_sprite ent = if ent.mutant then (" O|O ", "/|_|\\") else ent.sprite
  let get_damage ent = ent.damage
end

(*Sample enemy 1*)
module Deterministic = struct
  include Enemy

  let create ?(position = (0, 0)) ?(direction = Up) () =
    {
      sprite = ("(≧▽≦)", "(≧▽≦)");
      position;
      facing = direction;
      health = 1;
      damage = 1;
      range = 0;
      action_timer = 0;
      max_timer = 0;
      mutant = false;
    }

  (*the move function for the enemy*)
  let move dir (entity : t) =
    let new_position =
      match dir with
      | Left -> (fst entity.position - 1, snd entity.position)
      | Right -> (fst entity.position + 1, snd entity.position)
      | Up -> (fst entity.position, snd entity.position - 1)
      | Down -> (fst entity.position, snd entity.position + 1)
    in
    { entity with position = new_position }
end

(*sample enemy 2*)
module Moss2 = struct
  include Enemy

  let create ?(position = (0, 0)) ?(direction = Up) () =
    {
      sprite = ("(>▽<)", "(>▽<)");
      position;
      facing = direction;
      health = 1;
      damage = 2;
      range = 0;
      action_timer = 2;
      max_timer = 2;
      mutant = false;
    }

  let move dir (entity : t) =
    entity.action_timer <- entity.action_timer - 1;
    if entity.action_timer <= 0 then
      if entity.facing != dir then { entity with facing = dir }
      else
        let new_position =
          match entity.facing with
          | Left -> (fst entity.position - 1, snd entity.position)
          | Right -> (fst entity.position + 1, snd entity.position)
          | Up -> (fst entity.position, snd entity.position - 1)
          | Down -> (fst entity.position, snd entity.position + 1)
        in
        { entity with position = new_position; action_timer = entity.max_timer }
    else entity
end

(*sample ranged enemy*)
module Ranged = struct
  include Enemy

  let create ?(position = (0, 0)) ?(direction = Up) () =
    {
      sprite = ("____O", "__/\\_");
      position;
      facing = direction;
      health = 1;
      damage = 1;
      range = 6;
      action_timer = 3;
      max_timer = 3;
      mutant = false;
    }

  let move dir (entity : t) =
    entity.action_timer <- entity.action_timer - 1;
    if entity.action_timer <= 0 then
      if entity.facing != dir then { entity with facing = dir }
      else
        let new_position =
          match entity.facing with
          | Left -> (fst entity.position - 1, snd entity.position)
          | Right -> (fst entity.position + 1, snd entity.position)
          | Up -> (fst entity.position, snd entity.position - 1)
          | Down -> (fst entity.position, snd entity.position + 1)
        in
        { entity with position = new_position; action_timer = entity.max_timer }
    else entity
end

include Enemy

(**[enemy_types position direction] is a list of enemies at the given position
   and direction default if they are not given*)
let enemy_types ?(position = (0, 0)) ?(direction = Up) () =
  [
    Deterministic.create ~position ~direction ();
    Moss2.create ~position ~direction ();
    Ranged.create ~position ~direction ();
  ]

(**[move dir enemy] looks for the move funcion of the [enemy] and executes it
   based on the dir of attempted movement*)
let move enemy dir : t =
  match enemy.sprite with
  | "(≧▽≦)", "(≧▽≦)" -> Deterministic.move dir enemy
  | "(>▽<)", "(>▽<)" -> Moss2.move dir enemy
  | "____O", "__/\\_" -> Ranged.move dir enemy
  | _ -> failwith "should have all move matched"

(**[shoot enemy position dir] based on the enemy that the funtion is called on
   it creates different projectiles based on the stats of the enemy *)
let shoot enemy position direction =
  match enemy.sprite with
  | "(≧▽≦)", "(≧▽≦)" ->
      Projectile.create_projectile ~position ~velocity:(0, direction)
        ~damage:(Deterministic.get_damage enemy)
        ~lifespan:1 ()
  | "(>▽<)", "(>▽<)" ->
      Projectile.create_projectile ~position ~velocity:(0, direction)
        ~damage:(Moss2.get_damage enemy) ~lifespan:1 ()
  | "____O", "__/\\_" ->
      Projectile.create_projectile ~position ~velocity:(1, direction)
        ~damage:(Ranged.get_damage enemy) ~lifespan:3
        ~sprite_sheet:[ (Up, "↑"); (Down, "↓"); (Left, "←"); (Right, "→") ]
        ()
  | _ -> failwith "should have all move matched"

let take_damage dmg enemy = enemy.health <- enemy.health - dmg

let mutate enemy health dmg =
  enemy.health <- enemy.health + health;
  enemy.damage <- enemy.damage + dmg;
  enemy.mutant <- true
