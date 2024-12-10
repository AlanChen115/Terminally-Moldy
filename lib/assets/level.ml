open Utilities.Utility
open Utilities.Tile
open Entities.Entity
open Entities.Projectile
open Entities.Player
include Utilities.Board

type board = Utilities.Tile.t Board.t
(**[board] is a map from coordinates to tiles. *)

exception FileNotFound

let create_board file =
  let loaded_file = Csv.load file in
  let board_data =
    (*iterates over the csv using index cord system*)
    List.mapi
      (fun y_index lst ->
        List.mapi
          (fun x_index cell_type -> ((x_index, y_index), create_tile cell_type))
          lst)
      loaded_file
  in
  Board.of_list (List.flatten board_data)

let get_tile cord bord = Board.find_opt cord bord

(*get seen board is not used*)
let get_seen_board (brd : board) plyr : board =
  let px, py = plyr.position in
  let seen_board = ref Board.empty in
  for x = -plyr.visionRadius to plyr.visionRadius do
    for y = -plyr.visionRadius to plyr.visionRadius do
      seen_board :=
        match Board.find_opt (px + x, py + y) brd with
        | None -> Board.add (px + x, py + y) (create_tile " ") !seen_board
        | Some t -> Board.add (px + x, py + y) t !seen_board
    done
  done;
  !seen_board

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
        create_player_basic
          (fst player.position - 1, snd player.position)
          ~direction:Left
      else create_player_basic ~direction:Left player.position
  | Right ->
      if check_player_direction Right player brd then
        create_player_basic
          (fst player.position + 1, snd player.position)
          ~direction:Right
      else create_player_basic ~direction:Right player.position
  | Up ->
      if check_player_direction Up player brd then
        create_player_basic
          (fst player.position, snd player.position - 1)
          ~direction:Up
      else create_player_basic ~direction:Up player.position
  | Down ->
      if check_player_direction Down player brd then
        create_player_basic
          (fst player.position, snd player.position + 1)
          ~direction:Down
      else create_player_basic ~direction:Down player.position

let find_tile_opt pos brd = Board.find_opt pos brd
let find_tile pos brd = Board.find pos brd

let is_void brd (x, y) =
  if Board.mem (x, y) brd then (Board.find (x, y) brd).t_type = Void else true

let has_tile coor brd = Board.mem coor brd
let min_tile brd = Board.min_binding brd |> fst
let max_tile brd = Board.max_binding brd |> fst
