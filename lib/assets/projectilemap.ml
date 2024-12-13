open Utilities.Utility
open Entities.Player
open Utilities.Tile
open Level
include Utilities.Board

type t = Entities.Projectile.projectile list Utilities.Board.t

(**Abstraction Function: The Map
   [ [(k1,[v11...v1a]), (k2,[v21...v2b])... (kn,[vn1...vnm])]] contained in the
   board represents the collection of projectiles where each value is a list of
   all projectiles at that coordinate , and its position is its corresponding
   key ki in the map. The empty map represents a game with no projectiles. *)

(**Representation Invariant: When utilized with a corresponding level board, no
   projectiles may exist inside wall tiles.*)

let create_projectile_map = Board.empty

let add_projectile (active_set : t) (bullet : Entities.Projectile.projectile) :
    t =
  Board.add (Entities.Projectile.get_position bullet) [ bullet ] active_set

let do_projectile_actions (proj_brd : t ref) (brd : Level.board) =
  let new_projectile_map = ref Board.empty in
  !proj_brd
  |> Board.iter (fun position projectiles ->
         let new_projectiles =
           List.map Entities.Projectile.tick_projectile projectiles
         in
         new_projectiles
         |> List.filter (fun x -> Entities.Projectile.get_lifespan x >= 0)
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
let as_list brd = Board.fold (fun a b acc -> b @ acc) brd []

let rec remove_first lst coor dir =
  match lst with
  | [] -> []
  | h :: t ->
      if
        Entities.Projectile.get_direction h = dir
        && Entities.Projectile.get_position h = coor
      then t
      else h :: remove_first t coor dir

let remove_projectile coor dir (brd : t) =
  Board.update coor
    (fun x ->
      match x with
      | None -> failwith "Projectile not found!"
      | Some lst -> Some (remove_first lst coor dir))
    brd
