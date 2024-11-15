open Utility

type t = {
  sprite : image;
  position : coordinate;
  facing : direction;
}

let enemy_sprites = [ ("(≧▽≦)", "(≧▽≦)") ]

let make ?(position = (0, 0)) ?(direction = Up) number =
  { sprite = List.nth enemy_sprites number; position; facing = direction }
