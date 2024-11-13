open Utility

type t = {
  sprite : image;
  position : coordinate;
  facing : direction;
}

let enemy_sprites = [ ("-_-_-", "_-_-_") ]

let make ?(position = (0, 0)) ?(direction = Up) number =
  { sprite = List.nth enemy_sprites number; position; facing = direction }
