open Utilities.Utility
open Level
open Utilities.Tile
open Entities.Player
open Entities.Enemy

type t

val enemy_map : t

val spawn_enemy : t -> coordinate -> int -> unit
(**[spawn_enemy coordinate enemy_type] adds an enemy of type [enemy_type] at the
   location [coordinate]*)

val do_enemy_actions : Level.board -> Entities.Player.t -> unit
(**[do_enemy_actions board] goes through all enemies and does their actions*)

val has_enemy : coordinate -> t -> bool
val find_enemy : coordinate -> t -> Entities.Entity.t
