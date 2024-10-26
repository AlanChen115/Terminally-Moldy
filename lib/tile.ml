open Utility

type tile_type =
  | Vacant
  | Wall

type t = {
  t_type : tile_type;
  sprite : image;
  contents : int (*entity*) list;
}

let create_tile = function
  | "V" -> { t_type = Vacant; sprite = ("     ", "     "); contents = [] }
  | "W" -> { t_type = Wall; sprite = ("#####", "#####"); contents = [] }
  | _ -> failwith "unknown tile type"
