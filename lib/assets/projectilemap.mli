open Utilities.Utility
open Entities.Player
open Entities.Projectile
open Level

type t
(**[ t] represents all projectiles currently stored in the board*)

val do_projectile_actions : t ref -> Level.board -> unit
(**[do_projectile_actions proj_map] ticks all projectiles in the projectile map
   once. *)

val create_projectile_map : t ref
(**[create_projectile_map] is a ref to the projectile map. *)

val has_projectile : coordinate -> t -> bool
(**[has_projectile coor brd] returns whether or not there is a prohjectile
   present at a given coordiante. *)

val get_projectile : coordinate -> t -> Entities.Projectile.projectile list
(**[get_projectile coordinate brd] returns the projectile at a given coordinate.
   Requires: That the coordinate is a valid binding. Use opt version if unsure. *)

val get_projectile_opt :
  coordinate -> t -> Entities.Projectile.projectile list option
(**[get_projectile_opt coordinate brd] returns a projectile option that contain
   s none if there is no projectile at that coordinate, and some projectile
   otherwise. *)
