open Utility

module OrderedCoord : Map.OrderedType with type t = coordinate = struct
  type t = coordinate

  let compare (cord1 : t) (cord2 : t) =
    let x_diff = fst cord1 - fst cord2 in
    if x_diff = 0 then snd cord1 - snd cord2 else x_diff
end

module Board = Map.Make (OrderedCoord)
(**The Board module contains a type Board.t which is a Coordinate Map, and
   contains all map operations. *)

type 'a t = 'a Board.t

let print_bindings brd =
  Board.iter
    (fun (x, y) value ->
      print_endline ("(" ^ string_of_int x ^ "," ^ string_of_int y ^ ")"))
    brd
