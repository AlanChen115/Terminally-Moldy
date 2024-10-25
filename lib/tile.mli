open Utility
(**[tile] is a module with a type [Tile.t] depicting one tile on the map.

   Each tile will have a tile_type and a visual representation to be printed out
   on the board.

   TLDR: a tile has a type and a visual representation stored in a record. *)

type tile_type =
  | Vacant
  | Wall
      (**[tile_type] is an enumeraton depicting all possible types of tiles in
         the game.

         Initially, this will be just Vacant and Wall, but make code flexible to
         account for new types down the line. *)

type t = {
  t_type : tile_type;
  sprite : Utility.image;
}
(**[t] is a record with all relevant data of a tile.

   This is subject to change should we decide to add new fields to the record.*)

val create_empty : t
(**[create_empty] will return a new empty tile of type Vacant with it's
   representation being entirely spaces.*)

val create_wall : t
(**[create_wall] will return a new wall tile of type Wall with its sprite being
   "#####" "#####" on two separate lines. *)
