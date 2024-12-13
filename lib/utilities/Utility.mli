type coordinate = int * int
(**[coordinate] is a coordinate on the map to be interpreted as (x,y) *)

type image = string * string
(**[image] is a representation of a tile when printed out to the console.

   Each tile is 5 spaces by 2 lines. The first string is a five character string
   representing the upper portion of the sprite. The second string is a five
   character string representing the lower portion of the sprite. *)

type directionalImage = {
  upSprite : string * string;
  rightSprite : string * string;
  downSprite : string * string;
  leftSprite : string * string;
}
(**[directionalImage] is the representation of an entity where there is a sprite
   for each direction the entity could be facing. *)

type direction =
  | Up
  | Down
  | Left
  | Right

(**[direction] is the way an entity is facing. *)
