open Utility
open Tile

(**OrderedCoord is a module that uses the coordinate type, and adds a compare
   function to make it a Map.OrderedType. Coords are first compared by x
   coordinates, and if they are the same, then by Y coordinates.

   @author Aiden Caporaso, amc558*)
module OrderedCoord : Map.OrderedType with type t = coordinate = struct
  type t = coordinate

  let compare (cord1 : t) (cord2 : t) =
    let x_diff = fst cord1 - fst cord2 in
    if x_diff = 0 then snd cord1 - snd cord2 else x_diff
end

module Board = Map.Make (OrderedCoord)
(**The Board module contains a type Board.t which is a Coordinate Map, and
   contains all map operations. *)

type 'a board = Tile.t Board.t
(**['a board] is a map from coordinates to tiles. *)

exception FileNotFound

let create_board file =
  let loaded_file = Csv.load file in
  let board_data =
    List.mapi
      (fun y_index lst ->
        List.mapi
          (fun x_index cell_type -> ((x_index, y_index), create_tile cell_type))
          lst)
      loaded_file
  in
  Board.of_list (List.flatten board_data)

let get_seen_board brd plyr = failwith "TODO"
let display_board brd = failwith "TODO"
