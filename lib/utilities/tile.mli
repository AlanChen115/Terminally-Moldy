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
         the game.

         Initially, this will be just Vacant and Wall, but make code flexible to
         account for new types down the line. *)

type t = {
  t_type : tile_type;
  sprite : Utility.image;
  contents : (*entitty*) int list;
}
(**[t] is a record with all relevant data of a tile.

   This is subject to change should we decide to add new fields to the record.*)

val create_tile : string -> t
(**[create] will return a new empty [tile] of type dependent on [string] passed
   in with name of contents being either: "empty" or "wall" with representation
   as ' ' or '#'*)
