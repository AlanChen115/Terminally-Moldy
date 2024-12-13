open Projectile
open Utilities.Utility

module type Base_Gun = sig
  type gun_states =
    | Empty
    | Reloading
    | Idle
    | Fired

  type t = {
    state : gun_states;
    clip_size : int;
    ammo_count : int;
    reload_time : int * int;
  }

  val get_reload_time : t -> int * int
  val get_ammo_count : t -> int
  val get_clip_size : t -> int
  val get_state : t -> gun_states
  val get_state : t -> gun_states
  val reload_gun : t -> t
  val tick_gun : t -> t
end

module Base_Gun_Written : Base_Gun = struct
  type gun_states =
    | Empty
    | Reloading
    | Idle
    | Fired

  type t = {
    state : gun_states;
    clip_size : int;
    ammo_count : int;
    reload_time : int * int;
  }

  let get_reload_time gun = gun.reload_time
  let get_ammo_count gun = gun.ammo_count
  let get_clip_size gun = gun.clip_size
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

module type Create_Full_Gun = sig
  include Base_Gun

  val create : t
  val fire_gun : t -> coordinate -> direction -> t * projectile list
end

module Pistol : Create_Full_Gun = struct
  include Base_Gun_Written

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

module Cannon : Create_Full_Gun = struct
  include Base_Gun_Written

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
