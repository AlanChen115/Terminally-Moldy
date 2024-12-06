open Assets
open Utilities.Utility
open Entities.Player

type t
(**[t] is a unit comprised of all necessary game assets. *)

val create_director : string -> t

val display_board : t -> string list
(**[display_board] given any board (collection of tiles) return a printable
   String List List *)

val spawn_enemy : t -> coordinate -> int -> unit
(**[spawn_enemy coordinate enemy_type] adds an enemy of type [enemy_type] at the
   location [coordinate]*)

val move : direction -> t -> unit
val do_projectile_actions : t -> unit
val do_enemy_actions : t -> unit
val player_position : t -> coordinate

val get_player : t -> Entities.Player.t
(**[get_player dir] is the [player] of the game*)

val get_board : t -> Assets.Level.board
(**[get_board dir] is the [board] of the game*)
