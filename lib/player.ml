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
let create_player_basic ?(sprt = (" \\^/ ", " /*\\ ")) ?(direction = Up)
    ?(vR = 6) coor =
  { sprite = sprt; position = coor; facing = direction; visionRadius = vR }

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

let check_player_direction movement_direction player =
  movement_direction = player.facing

let move movement_direction player =
  match movement_direction with
  | "LEFT" ->
      if check_player_direction Left player then
        create_player_basic (fst player.position - 1, snd player.position)
      else create_player_basic ~direction:Left player.position
  | "RIGHT" ->
      if check_player_direction Right player then
        create_player_basic (fst player.position + 1, snd player.position)
      else create_player_basic ~direction:Right player.position
  | "UP" ->
      if check_player_direction Up player then
        create_player_basic (fst player.position, snd player.position + 1)
      else create_player_basic ~direction:Up player.position
  | "DOWN" ->
      if check_player_direction Down player then
        create_player_basic (fst player.position, snd player.position - 1)
      else create_player_basic ~direction:Down player.position
  | _ -> invalid_arg "Not a valid direction"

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
