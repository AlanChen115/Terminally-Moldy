open Utility
include Enemy

(* Returns the entity moved in the given direction. If not facing in the correct
   direction, turns the entity. Otherwise, changes the postition. *)
let move = move

let make_enemy ?(position = (0, 0)) ?(direction = Up) enemy_type =
  List.nth (enemy_types ~position ~direction ()) enemy_type

let get_sprite entity = entity.sprite
let get_position entity = entity.position

(* *choose action based on player position? *)
let enemy_choose_action enemy (p_x, p_y) =
  let x_diff = (enemy.position |> fst) - p_x in
  let y_diff = (enemy.position |> snd) - p_y in
  if abs x_diff + abs y_diff < enemy.range then
    failwith "attack player/shoot projectile"
  else
    let direction =
      if abs x_diff > abs y_diff && x_diff > 0 then Left
      else if abs x_diff > abs y_diff && x_diff < 0 then Right
      else if abs y_diff > abs x_diff && y_diff > 0 then Down
      else Up
    in
    move enemy direction
