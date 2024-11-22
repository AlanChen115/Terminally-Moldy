open Cs3110_final_project.Utility
open Weapon_lib.Projectile
include module type of Weapon_lib.Gun

type t

val create : t
(**[create] is a new gun, pistol type*)

val fire_gun : t -> coordinate -> direction -> t * projectile list
(**[fire_gun] is the gun post firing with a list of new projectiles it created*)
