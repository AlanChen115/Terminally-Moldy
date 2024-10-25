open Utility

(**OrderedCoord is a module that uses the coordinate type, and adds a compare
   function to make it a Map.OrderedType. Coords are first compared by x
   coordinates, and if they are the same, then by Y coordinates.

   @author Aiden Caporaso, amc558*)
module OrderedCoord : Map.OrderedType = struct
  type t = coordinate

  let compare (x : t) (y : t) =
    let x_diff = fst x - fst y in
    if x_diff = 0 then snd x - snd y else x_diff
end

module Board = Map.Make (OrderedCoord)
(**The Board module contains a type Board.t which is a Coordinate Map, and
   contains all map operations. *)

type 'a board = Tile.t Board.t
(**['a board] is a map from coordinates to tiles. *)

exception FileNotFound

let create_board file = failwith "TODO"
let get_seen_board brd plyr = failwith "TODO"
let display_board brd = failwith "TODO"
