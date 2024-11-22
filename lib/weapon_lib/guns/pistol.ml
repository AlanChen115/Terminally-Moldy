open Cs3110_final_project.Utility
open Weapon_lib.Projectile
include Weapon_lib.Gun

type t = gun

let create = create Idle 6 (1, 1)

let fire_gun gun coordinate direction =
  ( fire_gun gun,
    [
      create_projectile ~position:coordinate ~velocity:(2, direction) ~damage:2
        ~lifespan:6 ();
    ] )
