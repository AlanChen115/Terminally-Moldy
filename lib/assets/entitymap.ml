open Utilities.Utility
open Utilities.Tile
open Entities.Player
open Entities.Entity
open Level
include Utilities.Board

type t = Entities.Entity.t Board.t

let enemy_map = Board.empty
(*this is the reference fo the map of enemies*)

let spawn_enemy e_map position enemy_type =
  Board.add position (Entities.Entity.make_enemy ~position enemy_type) e_map

(* *choose action based on player position? *)
let enemy_choose_action enemy (p_x, p_y) =
  let position = Entities.Entity.get_position enemy in
  let x_diff = (position |> fst) - p_x in
  let y_diff = (position |> snd) - p_y in
  let direction =
    if (abs x_diff > abs y_diff || x_diff = 0) && y_diff > 0 then Up
    else if (abs x_diff > abs y_diff || x_diff = 0) && y_diff < 0 then Down
    else if (abs y_diff > abs x_diff || y_diff = 0) && x_diff > 0 then Left
    else Right
  in
  (* Temporarily Commented out. This code is not functional with the way the
     rest of the code works.d

     if abs x_diff + abs y_diff < Entities.Entity.get_range enemy then ( let
     projectile_position = match direction with | Left -> ((position |> fst) -
     1, position |> snd) | Right -> ((position |> fst) + 1, position |> snd) |
     Down -> (position |> fst, (position |> snd) - 1) | Up -> (position |> fst,
     (position |> snd) + 1) in create_projectile_map := Board.add
     projectile_position (Entities.Entity.shoot direction enemy)
     !create_projectile_map; enemy) else *)
  Entities.Entity.move enemy direction

let do_enemy_actions (brd : Level.board) player enemies =
  let new_enemy_map = ref Board.empty in
  Board.iter
    (fun old_coor enemy ->
      let updated_enemy = enemy_choose_action enemy player.position in
      let tile =
        match
          Level.find_tile_opt (Entities.Entity.get_position updated_enemy) brd
        with
        | None -> false
        | Some x -> x.t_type = Vacant || x.t_type = Finish
      in
      if tile then
        let () =
          if player.position = Entities.Entity.get_position updated_enemy then
            player.health <-
              player.health - Entities.Entity.get_damage updated_enemy
          else ()
        in
        new_enemy_map :=
          Board.add
            (Entities.Entity.get_position updated_enemy)
            updated_enemy !new_enemy_map
      else
        let () =
          if player.position = Entities.Entity.get_position enemy then
            player.health <- player.health - Entities.Entity.get_damage enemy
          else ()
        in
        new_enemy_map :=
          Board.add (Entities.Entity.get_position enemy) enemy !new_enemy_map)
    enemies;
  !new_enemy_map

let has_enemy pos (brd : t) = Board.mem pos brd
let find_enemy pos (brd : t) = Board.find pos brd
let remove_enemy = Board.remove
let enemy_number brd = Board.fold (fun (_, _) x acc -> acc + 1) brd 0
