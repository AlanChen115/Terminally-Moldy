open Utility

type tile_type =
  | Vacant
  | Wall

type t = {
  t_type : tile_type;
  sprite : image;
}

let create_empty = { t_type = Vacant; sprite = ("     ", "     ") }
let create_wall = { t_type = Wall; sprite = ("#####", "#####") }
