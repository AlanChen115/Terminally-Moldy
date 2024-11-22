open Projectile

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

let create state clip_size reload_time =
  { state; clip_size; ammo_count = clip_size; reload_time }

let get_state gun = gun.state
let reload_gun gun = { gun with state = Reloading }

let tick_gun gun =
  match gun.state with
  | Empty -> gun
  | Reloading ->
      let new_timer = snd gun.reload_time - 1 in
      if new_timer = 0 then
        { gun with state = Idle; ammo_count = gun.clip_size }
      else { gun with reload_time = (fst gun.reload_time, new_timer) }
  | Idle -> gun
  | Fired ->
      if gun.ammo_count = 0 then { gun with state = Empty }
      else { gun with state = Idle }

let fire_gun gun =
  if gun.state = Idle then
    { gun with state = Fired; ammo_count = gun.ammo_count - 1 }
  else gun
