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

let vision_function (player : t) =
  match player.facing with
  | Up ->
      fun x y ->
        (x * x) + (y * y) = player.visionRadius
        && y > abs (int_of_float (0.5 *. float_of_int x))
  | Down ->
      fun x y ->
        (x * x) + (y * y) = player.visionRadius
        && y > -abs (int_of_float (0.5 *. float_of_int x))
  | Left ->
      fun x y ->
        (x * x) + (y * y) = player.visionRadius
        && x > abs (int_of_float (0.5 *. float_of_int y))
  | Right ->
      fun x y ->
        (x * x) + (y * y) = player.visionRadius
        && x > -abs (int_of_float (0.5 *. float_of_int y))

let rec get_row plyr x y : coordinate list =
  let px, _ = plyr.position in
  if x <= px - plyr.visionRadius then [ (x, y) ]
  else (x, y) :: get_row plyr (x - 1) y

let rec get_all_tiles plyr y =
  let px, py = plyr.position in
  if y <= py - plyr.visionRadius then
    [ get_row plyr (px + plyr.visionRadius) y ]
  else get_row plyr (px + plyr.visionRadius) y :: get_all_tiles plyr (y - 1)

let seen_board plyr =
  get_all_tiles plyr ((plyr.position |> snd) + plyr.visionRadius)

let get_sprite plyr =
  match plyr.facing with
  | Up -> plyr.sprite.upSprite
  | Down -> plyr.sprite.downSprite
  | Left -> plyr.sprite.leftSprite
  | Right -> plyr.sprite.rightSprite
