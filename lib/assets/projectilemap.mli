open Utilities.Utility
open Entities.Player
open Entities.Projectile
open Level

type t
(**[t] represents all projectiles currently stored in the board*)

val do_projectile_actions : t ref -> Level.board -> unit
(**[do_projectile_actions proj_map brd] ticks all projectiles in the projectile
   map [proj_map] once based on a given level map [brd]. *)

val create_projectile_map : t ref
(**[create_projectile_map] is a ref to the projectile map. *)

val add_projectile : t -> projectile -> t

val has_projectile : coordinate -> t -> bool
(**[has_projectile coor brd] returns whether there is a projectile present at a
   given coordinate. *)

val get_projectile : coordinate -> t -> Entities.Projectile.projectile list
(**[get_projectile coordinate brd] returns the projectile at a given coordinate.
   Requires: That the coordinate is a valid binding. Use opt version if unsure. *)

val get_projectile_opt :
  coordinate -> t -> Entities.Projectile.projectile list option
(**[get_projectile_opt coordinate brd] returns a projectile option that contains
   none if there is no projectile at that coordinate, and some projectile
   otherwise. *)

val as_list : t -> Entities.Projectile.projectile list
(**[as_list proj_brd] gives a list of all projectiles in the projectile map. *)

val remove_projectile : coordinate -> direction -> t -> t
(**[remove_projectile coordinate direction proj_brd] removes a projectile at the
   position [coordinate] moving in the [direction] direction in proj_brd*)

val number_of_projectiles : t -> int
(**[number_of_projectiles t] returns the number of projectiles that currently
   exist in the projectile map. *)
