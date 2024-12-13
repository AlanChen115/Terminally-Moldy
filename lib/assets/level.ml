open Utilities.Utility
open Utilities.Tile
open Entities.Entity
open Entities.Projectile
open Entities.Gun
open Entities.Player
include Utilities.Board

type board = Utilities.Tile.t Board.t
(**[board] is a map from coordinates to tiles. *)

(**Abstraction Function: The Map [ [(k1,v1), (k2,v2)... (kn,vn)]] contained in
   the board represents the collection of tiles on the board where each tile is
   a value vi, and its position is its corresponding key ki in the map. The
   empty map represents a game with no tiles. *)

(**Representation Invariant: No two tiles may have the same mapping. *)

exception FileNotFound of string

let create_board file =
  try
    let loaded_file = Csv.load file in
    let board_data =
      (*iterates over the csv using index cord system*)
      List.mapi
        (fun y_index lst ->
          List.mapi
            (fun x_index cell_type ->
              ((x_index, y_index), create_tile cell_type))
            lst)
        loaded_file
    in
    Board.of_list (List.flatten board_data)
  with _ -> raise (FileNotFound file)

let get_tile cord bord = Board.find_opt cord bord

let check_player_direction movement_direction player (brd : board) =
  let px, py = player.position in
  movement_direction = player.facing
  &&
  match movement_direction with
  | Up -> (
      match Board.find_opt (px, py - 1) brd with
      | None -> false
      | Some x -> x.t_type = Vacant || x.t_type = Finish)
  | Down -> (
      match Board.find_opt (px, py + 1) brd with
      | None -> false
      | Some x -> x.t_type = Vacant || x.t_type = Finish)
  | Right -> (
      match Board.find_opt (px + 1, py) brd with
      | None -> false
      | Some x -> x.t_type = Vacant || x.t_type = Finish)
  | Left -> (
      match Board.find_opt (px - 1, py) brd with
      | None -> false
      | Some x -> x.t_type = Vacant || x.t_type = Finish)

let move movement_direction player brd =
  match movement_direction with
  | Left ->
      if check_player_direction Left player brd then
        move_player player
          (fst player.position - 1, snd player.position)
          ~direction:Left
      else move_player player ~direction:Left player.position
  | Right ->
      if check_player_direction Right player brd then
        move_player player
          (fst player.position + 1, snd player.position)
          ~direction:Right
      else move_player player ~direction:Right player.position
  | Up ->
      if check_player_direction Up player brd then
        move_player player
          (fst player.position, snd player.position - 1)
          ~direction:Up
      else move_player player ~direction:Up player.position
  | Down ->
      if check_player_direction Down player brd then
        move_player player
          (fst player.position, snd player.position + 1)
          ~direction:Down
      else move_player player ~direction:Down player.position

let fire_gun player = function
  | "Pistol" ->
      let new_gun, projectile_list =
        Pistol.fire_gun player.hand_gun player.position player.facing
      in
      ({ player with hand_gun = new_gun }, projectile_list)
  | "Cannon" ->
      let new_gun, projectile_list =
        Cannon.fire_gun player.secondary player.position player.facing
      in
      ({ player with secondary = new_gun }, projectile_list)
  | _ -> failwith "illegal gun type requested to fire"

let find_tile_opt pos brd = Board.find_opt pos brd
let find_tile pos brd = Board.find pos brd

let is_void brd (x, y) =
  if Board.mem (x, y) brd then (Board.find (x, y) brd).t_type = Void else true

let has_tile coor brd = Board.mem coor brd
let largest_tile brd = Board.max_binding brd
