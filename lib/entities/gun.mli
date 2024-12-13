open Utilities.Utility
open Projectile

module type Base_Gun = sig
  (**AF: [Base_Gun], a gun is a weapon that the player can hold, more specific
     of type pistol or cannon described below but both can be abstracted to a
     record that holds the values:; [state] is the current [gun_states] of
     either [Empty] [Reloading] [Idle] or [Fired];; [clip_size] is an [int] for
     the maximum amount of bullets a gun can hold;; [ammo_count] is an [int] for
     the current amount of bullets in the gun;; reload time is an [int * int]
     with the first value being the longest reload tiem possible and the second
     value being the amount of ticks before a reload is complete*)

  (**RI: clip_size >= ammo_count, ammo_count >= 0, if reload time is (fst,snd)
     then fst >= snd and snd >= 0*)

  type gun_states =
    | Empty (*no ammo, can go to Reloading*)
    | Reloading (*actively reloading, can go to Idle*)
    | Idle (*Has ammo, not firing; can go to either fired or reloading*)
    | Fired (*Just fired, can go to idle or empty*)
        (**[gun_states] are possible states for the gun to be in, will transfer
           between during normal game play*)

  type t = {
    state : gun_states;
    clip_size : int;
    ammo_count : int;
    reload_time : int * int;
  }

  val get_reload_time : t -> int * int
  (**[get_reload_time] returns the reload time pair, with the first value the
     max relaod tiem tha the second value the reload time of a given gun*)

  val get_ammo_count : t -> int
  (**[get_ammo_count] returns the ammo count of a given gun*)

  val get_clip_size : t -> int
  (**[get_clip_size] returns the max clip size of a given gun*)

  val get_state : t -> gun_states
  (**[get_state] returns the state of a given gun*)

  val reload_gun : t -> t
  (**[reload_gun] transisitons the state of a gun to its reload state*)

  val tick_gun : t -> t
  (**[tick_gun] updates the gun either by hcanging states or decrementing reload
     time or completing reload*)
end

module Base_Gun_Written : Base_Gun
(**[Base_Gun_Written] is a fleshed out implementation of the functions in
   [Base_Gun] priamrily used to avoid repetion of code and not for external use*)

module type Create_Full_Gun = sig
  (**[Create_Full_Gun] is the signature to create an actual gun, builds upon
     [Base_Gun]*)

  include Base_Gun

  val create : t
  (**[create] is a gun of the inehrited class, compleltly filled and primed*)

  val fire_gun : t -> coordinate -> direction -> t * projectile list
  (**[fire_gun] is the gun, fired (ie ammo counted/removed) and list of spawned
     projectiles from the gun*)
end

module Pistol : Create_Full_Gun
(**[Pistol] is a gun of type Pistol which inherits the AF and RI of
   [Create_Full_Gun]and consequently [Base_Gun]*)

module Cannon : Create_Full_Gun
(**[Pistol] is a gun of type Pistol which inherits the AF and RI of
   [Create_Full_Gun] and consequently [Base_Gun]*)
