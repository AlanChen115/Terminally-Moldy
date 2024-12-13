open Utility

type tile_type =
  | Vacant
  | Wall
  | Void
  | Finish

type t = {
  t_type : tile_type;
  sprite : image;
}

(**Abstraction function: t is a record with
   [ {t_type : tile_type; sprite:image}] where [t_type] represents the type of
   tile t is, and [sprite] is the image to be displayed to represent the tile
   during printing. *)

(**Representation Invariant: None*)

let create_tile = function
  | "V" -> { t_type = Vacant; sprite = ("·····", "·····") }
  | "W" -> { t_type = Wall; sprite = ("#####", "#####") }
  | "F" -> { t_type = Finish; sprite = ("0 0 0", " 0 0 ") }
  | _ -> { t_type = Void; sprite = ("     ", "     ") }
