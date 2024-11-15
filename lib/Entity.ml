open Utility
open Enemy

type t = {
  sprite : image;
  position : coordinate;
  facing : direction;
}

let make_enemy ?(position = (0, 0)) ?(direction = Up) number =
  { sprite = List.nth enemy_sprites number; position; facing = direction }

(* Returns the entity moved in the given direction. If not facing in the correct
   direction, turns the entity. Otherwise, changes the postition. *)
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

let get_sprite entity = entity.sprite
let get_position entity = entity.position

let enemy_choose_action enemy =
  let number = Random.int 4 in
  let direction =
    match number with
    | 0 -> Up
    | 1 -> Down
    | 2 -> Left
    | 3 -> Right
    | _ -> failwith "Should not be possible"
  in
  move direction enemy
