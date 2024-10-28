open Utility
open Tile
open Player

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
    (*iterates over the csv using index cord system*)
    List.mapi
      (fun y_index lst ->
        List.mapi
          (fun x_index cell_type -> ((x_index, y_index), create_tile cell_type))
          lst)
      loaded_file
  in
  Board.of_list (List.flatten board_data)

(**[text_from_tile] is the text reper of either the top boundry, first or second
   row, or bottom boundry depented on flag passed in*)
let text_from_tile (brd : Tile.t Board.t) (cord : coordinate) line =
  if Board.mem cord brd then
    match line with
    | "top" | "bottom" -> " --- "
    (*Lazy implementation need to accoutn for objects on tile later/remove
      barriers between walls*)
    | "row1" -> fst (Board.find cord brd).sprite
    | "row2" -> snd (Board.find cord brd).sprite
    | _ -> failwith "Tile Undefined line"
  else "     "

let is_tile_void brd (x, y) =
  if Board.mem (x, y) brd then (Board.find (x, y) brd).t_type = Void else true

(**[helper_combo] is the helper function for printable_board_from_list used to
   help delimit spacing issues printing tiles bigger than 1*)
let helper_combo output brd x max_x y max_y line =
  let top_tile_is_void = is_tile_void brd (x, y - 1) in
  let bottom_tile_is_void = is_tile_void brd (x, y + 1) in
  let left_tile_is_void = is_tile_void brd (x - 1, y) in
  let right_tile_is_void = is_tile_void brd (x + 1, y) in
  let current_tile_is_void = is_tile_void brd (x, y) in
  let line_index =
    match line with
    | "top" -> 0
    | "row1" -> 1
    | "row2" -> 2
    | "bottom" -> 3
    | _ -> failwith "Invalid line type"
  in
  let index = (y * 3) + line_index in
  let is_middle_row = line_index = 1 || line_index = 2 in
  let left_border =
    if
      is_middle_row
      && ((not current_tile_is_void)
         || (current_tile_is_void && not left_tile_is_void))
    then "|"
    else " "
  in
  let right_border =
    if
      is_middle_row
      && x = max_x - 1
      && ((not current_tile_is_void)
         || (current_tile_is_void && not right_tile_is_void))
    then "|"
    else ""
  in
  let tile_text =
    match
      (current_tile_is_void, top_tile_is_void, bottom_tile_is_void, line_index)
    with
    | true, true, _, 0 -> "     "
    | true, _, true, 3 -> "     "
    | _ -> text_from_tile brd (x, y) line
  in

  output.(index) <- output.(index) ^ left_border ^ tile_text ^ right_border

(**[printable_board_from_list] ****NEEDS TO BE MODIFIED TO WORK WITH MISSING
   TILES FOR NON SQUARE BOARDS AND FOR PLAYER NOT SEEN**** given a board, is a
   string list that can be iterated through and printed out on the main screen*)
let printable_board_from_list brd max_cord min_cord =
  let max_x = fst max_cord - fst min_cord + 1 in
  let max_y = snd max_cord - snd min_cord + 1 in
  let output = Array.make ((max_y * 3) + 1) "" in
  let y = ref 0 in
  while !y < max_y do
    let x = ref 0 in
    while !x < max_x do
      List.iter
        (helper_combo output brd !x max_x !y max_y)
        [ "top"; "row1"; "row2" ];
      if !y = max_y - 1 then helper_combo output brd !x max_x !y max_y "bottom";
      x := !x + 1
    done;
    y := !y + 1
  done;
  Array.to_list output

let display_board brd =
  let max_cord = fst (Board.max_binding brd) in
  let min_cord = fst (Board.min_binding brd) in
  printable_board_from_list brd max_cord min_cord

let get_seen_board (brd : 'a board) (plyr : Player.t) : 'a board =
  let px, py = plyr.position in
  let seen_board = ref Board.empty in
  for x = 0 - plyr.visionRadius to plyr.visionRadius do
    for y = 0 - plyr.visionRadius to plyr.visionRadius do
      seen_board :=
        match Board.find_opt (px + x, py + y) brd with
        | None -> Board.add (px + x, py + y) (create_tile " ") !seen_board
        | Some t -> Board.add (px + x, py + y) t !seen_board
    done
  done;
  !seen_board

let check_player_direction movement_direction player (brd : 'a board) =
  let px, py = player.position in
  movement_direction = player.facing
  &&
  match movement_direction with
  | Up -> (
      match Board.find_opt (px, py - 1) brd with
      | None -> false
      | Some x when x.t_type != Vacant -> false
      | _ -> true)
  | Down -> (
      match Board.find_opt (px, py + 1) brd with
      | None -> false
      | Some x when x.t_type != Vacant -> false
      | _ -> true)
  | Right -> (
      match Board.find_opt (px + 1, py) brd with
      | None -> false
      | Some x when x.t_type != Vacant -> false
      | _ -> true)
  | Left -> (
      match Board.find_opt (px - 1, py) brd with
      | None -> false
      | Some x when x.t_type != Vacant -> false
      | _ -> true)

let move movement_direction player brd =
  match movement_direction with
  | Left ->
      if check_player_direction Left player brd then
        create_player_basic
          (fst player.position - 1, snd player.position)
          ~direction:Left
      else create_player_basic ~direction:Left player.position
  | Right ->
      if check_player_direction Right player brd then
        create_player_basic
          (fst player.position + 1, snd player.position)
          ~direction:Right
      else create_player_basic ~direction:Right player.position
  | Up ->
      if check_player_direction Up player brd then
        create_player_basic
          (fst player.position, snd player.position - 1)
          ~direction:Up
      else create_player_basic ~direction:Up player.position
  | Down ->
      if check_player_direction Down player brd then
        create_player_basic
          (fst player.position, snd player.position + 1)
          ~direction:Down
      else create_player_basic ~direction:Down player.position

let print_bindings brd =
  Board.iter
    (fun (x, y) value ->
      print_endline ("(" ^ string_of_int x ^ "," ^ string_of_int y ^ ")"))
    brd
