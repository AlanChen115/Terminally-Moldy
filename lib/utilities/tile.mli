open Utility
(**[tile] is a module with a type [Tile.t] depicting one tile on the map.

   Each tile will have a tile_type and a visual representation to be printed out
   on the board.

   TLDR: a tile has a type and a visual representation stored in a record. *)

type tile_type =
  | Vacant
  | Wall
  | Void
  | Finish
      (**[tile_type] is an enumeraton depicting all possible types of tiles in
         the game.*)

type t = {
  t_type : tile_type;
  sprite : Utility.image;
}
(**[t] is a record with all relevant data of a tile. [t_type] is the type of the
   tile [sprite] is the image that should be displayed when printing *)

val create_tile : string -> t
(**[create] will return a new empty [tile] of type dependent on [string] passed
   in with name of contents being either: "empty" or "wall" with representation
   as ' ' or '#'*)
