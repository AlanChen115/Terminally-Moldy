open Utilities.Utility
open Entities.Player
open Utilities.Tile
open Level
include Utilities.Board

type t = Entities.Projectile.projectile list Utilities.Board.t

let create_projectile_map = ref Board.empty

(* let do_projectile_actions proj_brd (brd : Level.board) = let
   new_projectile_map = ref Board.empty in Board.iter (fun position projectile
   -> let new_projectile = Entities.Projectile.tick_projectile projectile in if
   match Level.find_tile_opt (Entities.Projectile.get_position new_projectile)
   brd with | Some t -> t.t_type <> Wall | None -> true then new_projectile_map
   := Board.add (Entities.Projectile.get_position new_projectile) new_projectile
   !new_projectile_map else ()) !proj_brd; proj_brd := !new_projectile_map *)
let do_projectile_actions (proj_brd : t ref) (brd : Level.board) =
  let new_projectile_map = ref Board.empty in
  !proj_brd
  |> Board.iter (fun position projectiles ->
         let new_projectiles =
           List.map Entities.Projectile.tick_projectile projectiles
         in
         new_projectiles
         |> List.iter (fun projectile ->
                let projectile_position =
                  Entities.Projectile.get_position projectile
                in
                if
                  match Level.find_tile_opt projectile_position brd with
                  | None -> true
                  | Some t -> t.t_type <> Wall
                then
                  new_projectile_map :=
                    match
                      Board.find_opt projectile_position !new_projectile_map
                    with
                    | None ->
                        Board.add projectile_position [ projectile ]
                          !new_projectile_map
                    | Some t ->
                        Board.add projectile_position (projectile :: t)
                          !new_projectile_map));
  proj_brd := !new_projectile_map

let has_projectile coor brd = Board.mem coor brd
let get_projectile coor brd = Board.find coor brd
let get_projectile_opt coor brd = Board.find_opt coor brd
