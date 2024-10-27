open Utility

type t = {
  sprite : image;
  position : coordinate;
  facing : direction;
  visionRadius : int;
}

let blank_player =
  {
    sprite = ("     ", "     ");
    position = (0, 0);
    facing = Up;
    visionRadius = 6;
  }

(*optional arg as a defualt sprite*)
let create_player_basic ?(sprt = (" \\^/ ", " /*\\ ")) coor =
  { blank_player with sprite = sprt; position = coor }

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
