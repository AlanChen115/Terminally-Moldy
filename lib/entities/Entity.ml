open Utilities.Utility
include Enemy

(* Returns the entity moved in the given direction. If not facing in the correct
   direction, turns the entity. Otherwise, changes the postition. *)
let move = move

let make_enemy ?(position = (0, 0)) ?(direction = Up) enemy_type =
  List.nth (enemy_types ~position ~direction ()) enemy_type

let get_sprite entity = entity.sprite
let get_position entity = entity.position
let get_range entity = entity.range
let get_health entity = entity.health
let get_damage entity = entity.damage

(*returns a projectile that the enemy shoots*)
let shoot direction enemy =
  match direction with
  | Up -> shoot enemy enemy.position Down
  | Down -> shoot enemy enemy.position Up
  | x -> shoot enemy enemy.position x
