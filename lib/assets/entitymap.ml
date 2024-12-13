open Utilities.Utility
open Utilities.Tile
open Entities.Player
open Entities.Entity
open Level
open Projectilemap
open Entities.Projectile
include Utilities.Board

type t = Entities.Entity.t Board.t

(**Abstraction Function: The Map [ [(k1,v1), (k2,v2)... (kn,vn)]] contained in
   the board represents the collection of enemies on the board where each enemy
   is a value vi, and its position is its corresponding key ki in the map. The
   empty map represents a game with no enemies. *)

(**Representation Invariant: No two entities may be at the same loation. When
   used with a corresponding Level.t, to enemies are allowed to exist on
   non-standable tiles. *)

let enemy_map = Board.empty
let has_enemy pos (brd : t) = Board.mem pos brd
let find_enemy pos (brd : t) = Board.find pos brd
let find_enemy_opt pos (brd : t) = Board.find_opt pos brd
let remove_enemy = Board.remove
let enemy_number brd = Board.fold (fun (_, _) x acc -> acc + 1) brd 0

let mutant_number brd =
  Board.fold (fun (_, _) x acc -> if is_mutant x then acc + 1 else acc) brd 0

let spawn_enemy e_map position enemy_type =
  Board.add position (Entities.Entity.make_enemy ~position enemy_type) e_map

(* *choose action based on player position? *)
let enemy_choose_action enemy projectilemap (p_x, p_y) =
  let position = Entities.Entity.get_position enemy in
  let x_diff = (position |> fst) - p_x in
  let y_diff = (position |> snd) - p_y in
  let direction =
    if (abs x_diff > abs y_diff || x_diff = 0) && y_diff > 0 then Up
    else if (abs x_diff > abs y_diff || x_diff = 0) && y_diff < 0 then Down
    else if (abs y_diff > abs x_diff || y_diff = 0) && x_diff > 0 then Left
    else Right
  in

  if abs x_diff + abs y_diff < Entities.Entity.get_range enemy then (
    projectilemap :=
      Projectilemap.add_projectile !projectilemap
        (Entities.Entity.shoot direction enemy);
    enemy)
  else Entities.Entity.move enemy direction

let do_enemy_actions (brd : Level.board) projectilemap player enemies =
  let new_enemy_map = ref Board.empty in
  Board.iter
    (fun old_coor enemy ->
      let updated_enemy =
        enemy_choose_action enemy projectilemap player.position
      in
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
            let () =
              player.health <-
                player.health - Entities.Entity.get_damage updated_enemy
            in
            player.kill_streak <- 0
          else ()
        in
        if has_enemy (Entities.Entity.get_position updated_enemy) !new_enemy_map
        then
          mutate
            (Board.find
               (Entities.Entity.get_position updated_enemy)
               !new_enemy_map)
            (get_health updated_enemy)
            (Entities.Entity.get_damage updated_enemy)
        else
          new_enemy_map :=
            Board.add
              (Entities.Entity.get_position updated_enemy)
              updated_enemy !new_enemy_map
      else
        let () =
          if player.position = Entities.Entity.get_position enemy then
            let () =
              player.health <- player.health - Entities.Entity.get_damage enemy
            in
            player.kill_streak <- 0
          else ()
        in
        if has_enemy (Entities.Entity.get_position enemy) !new_enemy_map then
          mutate
            (Board.find (Entities.Entity.get_position enemy) !new_enemy_map)
            (get_health enemy)
            (Entities.Entity.get_damage enemy)
        else
          new_enemy_map :=
            Board.add (Entities.Entity.get_position enemy) enemy !new_enemy_map)
    enemies;
  !new_enemy_map
