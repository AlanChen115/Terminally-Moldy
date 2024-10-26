open Utility

type t = {
  sprite : image;
  position : coordinate;
  facing : direction;
}

let blank_player =
  { sprite = ("     ", "     "); position = (0, 0); facing = Up }

(*optional arg as a defualt sprite*)
let create_player_basic ?(sprt = (" \\^/ ", " /*\\ ")) coor =
  { blank_player with sprite = sprt; position = coor }
