open Utilities.Utility

type t = {
  sprite : directionalImage;
  position : coordinate;
  facing : direction;
  visionRadius : int;
  mutable health : int;
}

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
    health = 3;
  }

let default_sprite =
  {
    upSprite = (" |^| ", " /-\\ ");
    rightSprite = (" \\__\\", " /--/");
    leftSprite = ("/__/ ", "\\--\\ ");
    downSprite = (" \\-/ ", " |v| ");
  }

(*optional arg as a defualt sprite*)
let create_player_basic ?(sprt = default_sprite) ?(direction = Up) ?(vR = 4)
    coor =
  {
    sprite = sprt;
    position = coor;
    facing = direction;
    visionRadius = vR;
    health = 3;
  }

let get_sprite plyr =
  match plyr.facing with
  | Up -> plyr.sprite.upSprite
  | Down -> plyr.sprite.downSprite
  | Left -> plyr.sprite.leftSprite
  | Right -> plyr.sprite.rightSprite
