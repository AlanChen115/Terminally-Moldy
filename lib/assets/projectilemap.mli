open Utilities.Utility
open Entities.Player
open Level

type t
(**[ t] represents all projectiles currently stored in the board*)

val do_projectile_actions : t ref -> Level.board -> unit
(**[do_projectile_actions proj_map] ticks all projectiles in the projectile map
   once. *)

val create_projectile_map : t ref
(**[create_projectile_map] is a ref to the projectile map. *)
