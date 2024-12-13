open Utilities.Utility
open Gun

type t = {
  sprite : directionalImage;
  position : coordinate;
  facing : direction;
  visionRadius : int;
  hand_gun : Pistol.t;
  secondary : Cannon.t;
  mutable health : int;
  mutable kill_streak : int;
  last_fired_weapon : int;
}
(*AF and RI in MLI. *)

let blank_player =
  {
    sprite =
      {
        upSprite = ("     ", "     ");
        rightSprite = ("     ", "     ");
        leftSprite = ("     ", "     ");
        downSprite = ("     ", "     ");
      };
    position = (0, 0);
    facing = Up;
    visionRadius = 6;
    hand_gun = Pistol.create;
    secondary = Cannon.create;
    health = 3;
    last_fired_weapon = 1;
    kill_streak = 0;
  }

let default_sprite =
  {
    upSprite = (" |^| ", " /-\\ ");
    rightSprite = (" \\__\\", " /--/");
    leftSprite = ("/__/ ", "\\--\\ ");
    downSprite = (" \\-/ ", " |v| ");
  }

let max_player_health = 7

(*optional arg as a defualt sprite*)
let create_player_basic ?(sprt = default_sprite) ?(direction = Up) ?(vR = 4)
    coor =
  {
    sprite = sprt;
    position = coor;
    facing = direction;
    visionRadius = vR;
    hand_gun = Pistol.create;
    secondary = Cannon.create;
    health = max_player_health;
    last_fired_weapon = 1;
    kill_streak = 0;
  }

let move_player player ?(direction = Up) new_coor =
  { player with position = new_coor; facing = direction }

let get_sprite plyr =
  match plyr.facing with
  | Up -> plyr.sprite.upSprite
  | Down -> plyr.sprite.downSprite
  | Left -> plyr.sprite.leftSprite
  | Right -> plyr.sprite.rightSprite
