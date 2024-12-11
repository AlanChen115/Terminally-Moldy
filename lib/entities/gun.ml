open Projectile
open Utilities.Utility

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

  val get_state : gun -> gun_states
  (**[get_state] returns the state of a given gun*)

  val reload_gun : gun -> gun
  (**[reload_gun] transisitons the state of a gun to its reload state*)

  val tick_gun : gun -> gun
  (**[tick_gun] updates the gun either by hcanging states or decrementing reload
     time or completing reload*)
end

module Base_Gun : Gun = struct
  type gun_states =
    | Empty
    | Reloading
    | Idle
    | Fired

  type gun = {
    state : gun_states;
    clip_size : int;
    ammo_count : int;
    reload_time : int * int;
  }

  type t = gun

  let get_state gun = gun.state
  let reload_gun gun = { gun with state = Reloading }

  let tick_gun gun =
    match gun.state with
    | Empty -> gun
    | Reloading ->
        let new_timer = snd gun.reload_time - 1 in
        if new_timer = 0 then
          {
            gun with
            state = Idle;
            ammo_count = gun.clip_size;
            reload_time = (fst gun.reload_time, fst gun.reload_time);
          }
        else { gun with reload_time = (fst gun.reload_time, new_timer) }
    | Idle -> gun
    | Fired -> { gun with state = Idle }
end

module type helper_gun_sig = sig
  include Gun

  val create : t
  val reload_gun : t -> t
  val tick_gun : t -> t
  val fire_gun : t -> coordinate -> direction -> t * projectile list
end

module Pistol : helper_gun_sig = struct
  include Base_Gun

  type t = gun

  let create =
    { state = Idle; clip_size = 6; ammo_count = 6; reload_time = (1, 1) }

  let fire_gun gun coordinate direction =
    let prior_ammo = gun.ammo_count in
    if gun.state = Idle then
      ( {
          gun with
          state = (if prior_ammo = 1 then Empty else Fired);
          ammo_count = prior_ammo - 1;
        },
        [
          create_projectile ~position:coordinate ~velocity:(1, direction)
            ~damage:2 ~lifespan:6
            ~sprite_sheet:[ (Up, "^"); (Down, "v"); (Left, "<"); (Right, ">") ]
            ();
        ] )
    else (gun, [])
end

module Cannon : helper_gun_sig = struct
  include Base_Gun

  type t = gun

  let create =
    { state = Idle; clip_size = 1; ammo_count = 1; reload_time = (4, 4) }

  let fire_gun gun coordinate direction =
    let prior_ammo = gun.ammo_count in
    if gun.state = Idle then
      ( {
          gun with
          state = (if prior_ammo = 1 then Empty else Fired);
          ammo_count = prior_ammo - 1;
        },
        [
          create_projectile ~position:coordinate ~velocity:(1, direction)
            ~damage:10 ~lifespan:6
            ~sprite_sheet:[ (Up, "o"); (Down, "o"); (Left, "o"); (Right, "o") ]
            ();
        ] )
    else (gun, [])
end
