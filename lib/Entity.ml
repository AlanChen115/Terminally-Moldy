open Utility
include Enemy

(* Returns the entity moved in the given direction. If not facing in the correct
   direction, turns the entity. Otherwise, changes the postition. *)
let move = move

let make_enemy ?(position = (0, 0)) ?(direction = Up) enemy_type =
  List.nth (enemy_types ~position ~direction ()) enemy_type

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
  move enemy direction
