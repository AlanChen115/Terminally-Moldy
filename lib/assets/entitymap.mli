open Utilities.Utility
open Level
open Utilities.Tile
open Entities.Player
open Entities.Enemy
open Projectilemap

type t
(**[t] represents a map containing all existing enemies in the game. *)

val enemy_map : t
(**[enemy_map] is an enemy map with nothing added to it. *)

val spawn_enemy : t -> coordinate -> int -> t
(**[spawn_enemy enemy coordinate enemy_type] adds an enemy of type [enemy_type]
   at the location [coordinate]*)

val do_enemy_actions :
  Level.board -> Projectilemap.t ref -> Entities.Player.t -> t -> t
(**[do_enemy_actions board projectiles player enemies ] simulates one tick for
   every enemy in [enemies] and returns the updated enemy_map. Enemy decisions
   are based on the [player], and enemies may shoot projectiles which are added
   to [projectiles]. If enemies move on top of each other, they will merge
   together and become mutants. *)

val has_enemy : coordinate -> t -> bool
(**[has_enemy coor t] returns whether or not an enemy exists at a coordinate
   [coor] in an enemy map [t]*)

val find_enemy : coordinate -> t -> Entities.Entity.t
(**[find_enemy coor t] returns the enemy at a coordinate [coor] in an enemy map
   [t]. Requires: There must be an enemy at this coordinate. *)

val find_enemy_opt : coordinate -> t -> Entities.Entity.t option
(**[find_enemy_opt coor t] returns some enemy at a coordinate [coor] in an enemy
   map [t] or none if the enemy is not there *)

val remove_enemy : coordinate -> t -> t
(**[remove_enemy coor t] removes the entity at coordinate [coor] in [t].*)

val enemy_number : t -> int
(**[enemy_number brd] is the number of enemies on [brd]*)

val mutant_number : t -> int
(**[mutant_number brd] is the number of mutant enemies on [brd]*)
