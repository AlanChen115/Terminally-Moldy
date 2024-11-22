open Cs3110_final_project.Utility
open Weapon_lib.Projectile
include Weapon_lib.Gun

type t = gun

let create = create Idle 1 (4, 4)

let fire_gun gun coordinate direction =
  ( fire_gun gun,
    [
      create_projectile ~position:coordinate ~velocity:(3, direction) ~damage:10
        ~lifespan:6
        ~sprite_sheet:[ (Up, "o"); (Down, "o"); (Left, "o"); (Right, "o") ]
        ();
    ] )
