open Cs3110_final_project.Utility

(**[gun_states] are possible states for the gun to be in, will transfer between
   during normal game play*)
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
(**generic [Gun] record value storing state max clip size current ammount count
   and time it takes to reload*)

val create : gun_states -> int -> int * int -> gun
(**[create] is a helper function meant for child calls, if called drectly then
   undefined behavior will occur*)

val get_state : gun -> gun_states
(**[get_state] returns the state of a given gun*)

val reload_gun : gun -> gun
(**[reload_gun] transisitons the state of a gun to its reload state*)

val tick_gun : gun -> gun
(**[tick_gun] updates the gun either by hcanging states or decrementing reload
   time or completing reload*)

val fire_gun : gun -> gun
(**[fire_gun] is a helper function meant for child calls, if called drectly then
   undefined behavior will occur, just decrements ammo of the gun by one to
   avoid repetative calls*)
