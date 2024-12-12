open Utilities.Utility
open Projectile

module type Gun = sig
  type t

  (**[gun_states] are possible states for the gun to be in, will transfer
     between during normal game play*)
  type gun_states =
    | Empty (*no ammo, can go to Reloading*)
    | Reloading (*actively reloading, can go to Idle*)
    | Idle (*Has ammo, not firing; can go to either fired or reloading*)
    | Fired (*Just fired, can go to idle or empty*)

  type gun = {
    state : gun_states;
    clip_size : int;
    ammo_count : int;
    reload_time : int * int;
  }
  (**generic [Gun] record value storing state max clip size current ammount
     count and time it takes to reload*)

  val get_reload_time : gun -> int * int
  (**[get_reload_time] returns the reload time pair, with the first value the
     max relaod tiem tha the second value the reload time of a given gun*)

  val get_ammo_count : gun -> int
  (**[get_ammo_count] returns the ammo count of a given gun*)

  val get_clip_size : gun -> int
  (**[get_clip_size] returns the max clip size of a given gun*)

  val get_state : gun -> gun_states
  (**[get_state] returns the state of a given gun*)

  val reload_gun : gun -> gun
  (**[reload_gun] transisitons the state of a gun to its reload state*)

  val tick_gun : gun -> gun
  (**[tick_gun] updates the gun either by hcanging states or decrementing reload
     time or completing reload*)
end

module Base_Gun : Gun

module type helper_gun_sig = sig
  include Gun

  val create : t
  (**[create] is a gun of the inehrited class, compleltly filled and primed*)

  val get_reload_time : t -> int * int
  val get_ammo_count : t -> int
  val get_clip_size : t -> int
  val get_state : t -> gun_states
  val reload_gun : t -> t
  val tick_gun : t -> t

  val fire_gun : t -> coordinate -> direction -> t * projectile list
  (**[fire_gun] is the gun, fired (ie ammo counted/removed) and list of spawned
     projectiles from the gun*)
end

module Pistol : helper_gun_sig
(**[Pistol] is a gun of type Pistol*)

module Cannon : helper_gun_sig
(**[Cannon] is a gun of type Pistol*)
