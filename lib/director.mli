open Assets
open Utilities.Utility
open Entities.Player

exception Dead of int

type t
(**[t] is a unit comprised of all necessary game assets. *)

val create_director : string -> string -> t
(**[create_director lvl] creates a new blank director object for a game on map
   [lvl]. Requires: [lvl] is a valid file location Requires: That [lvl]
   corresponds to a valid map_data file. *)

val display_board : t -> string list
(**[display_board] given any board (collection of tiles) return a printable
   String List List *)

val spawn_enemy : t -> coordinate -> int -> unit
(**[spawn_enemy coordinate enemy_type] adds an enemy of type [enemy_type] at the
   location [coordinate]*)

val spawn_enemies : unit -> t -> unit
(**[spawn_enemies () dir] spawns a random number of enemies up to the cap in
   valid squares there is a base cooldown of 5 turns*)

val move : direction -> t -> unit
(**[move dir t] moves the player in a direction [dir]. If the player is not
   facing that direction, move in that direction. If the player attempts to walk
   into an enemy or a non-passable tile, will remain in place. *)

val fire_gun : t -> string -> unit
(**[fire_gun t] takes the current direction and facing of the player and fires
   the gun in the forward direction *)

val reload_gun : t -> string -> unit
(**[reload_gun t] updates the state of the passed in gun name to be reloading *)

val do_projectile_actions : t -> unit
(**[do_projectile_actions t] will tick all projectiles in a game once.*)

val do_enemy_actions : t -> unit
(**[do_enemy_actions] will tick all enemies in the game once. *)

val update_gun_states : t -> unit
(**[update_gun_states] will update the states of the player's guns *)

val player_position : t -> coordinate
(**[player_position dir] returns the current coordinate position of the player. *)

val get_player : t -> Entities.Player.t
(**[get_player dir] is the [player] of the game*)

val get_board : t -> Assets.Level.board
(**[get_board dir] is the [board] of the game*)

val collisions : t -> unit
(**[collisions dir] simulates collisions between enemies/the player and
   projectiles, removing durability and health accordingly. *)

(*functions used for testing*)

val get_entitymap : t -> Assets.Entitymap.t
(**[get_entitymap dir] is the [entitymap] of the board*)

val get_projectilemap_ref : t -> Assets.Projectilemap.t ref
(**[get_projectilemap dir] is the [projectilemap] of the board*)

val get_player : t -> Entities.Player.t
(**[get_player dir] is the [player] of the board*)

val display_board_without_hud : t -> string list
(**[display_board_without_hud] given any board (collection of tiles) return a
   printable String List without the hud attached*)

val enemy_count : t -> int
(**[enemy_count dir] returns the number of currently existing enemies in the
   game. *)

val projectile_count : t -> int
(**[projectile_count dir] returns the number of currently existing projectiles
   in the game. *)

val killed_count : t -> int
(**[killer_count dir] returns the number of enemies that have been killed in the
   game. *)

val health : t -> int
(**[health dir] returns the current health of the player. *)

val spawn_projectile : Entities.Projectile.projectile -> t -> unit
(**[spawn_projectile proj dir] inserts the projectile into the director's entity
   map. *)

val mutants : t -> int
(**[mutants dir] returns the number of mutant enemies in the game. *)

val kill_streak : t -> int
(**[kill_streak dir] returns the player's current kill streak. *)
