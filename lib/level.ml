open Utility
open Tile
open Player
open Entity
open Projectile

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

let enemy_map = ref Board.empty
(*this is the reference fo the map of enemies*)

type 'a projectile_map = projectile Board.t

let create_projectile_map = ref Board.empty

exception FileNotFound

let print_bindings brd =
  Board.iter
    (fun (x, y) value ->
      print_endline ("(" ^ string_of_int x ^ "," ^ string_of_int y ^ ")"))
    brd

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

let get_tile cord bord = Board.find_opt cord bord

let is_void brd (x, y) =
  if Board.mem (x, y) brd then (Board.find (x, y) brd).t_type = Void else true

(**[vertical_line_merge] is the function handling merging vertically-connected
   tiles visually during printing. Either it outputs a "-----", indicating that
   the tiles should have visual separation, or another five-long string,
   indicating that the tile should be merged using the string as the separation
   between.*)
let vertical_line_merge brd x y =
  if false then "-----"
  else if (not (Board.mem (x, y) brd)) || not (Board.mem (x, y + 1) brd) then
    "-----"
  else
    let left = Board.find (x, y) brd in
    let below = Board.find (x, y + 1) brd in
    if left.t_type != below.t_type then "-----"
    else
      match left.t_type with
      | Wall -> "#####"
      | Finish | Void -> "     "
      | Vacant -> "·····"

(**[text_from_tile] is the text repr of either the top boundary, first or second
   row, or bottom boundary depended on flag passed in*)
let text_from_tile (brd : Tile.t Board.t) (cord : coordinate) line =
  if is_void brd cord then
    match line with
    | "bottom" -> " --- "
    | "row1" | "row2" -> "     "
    | "top" -> if is_void brd (fst cord, snd cord - 1) then "     " else "^^^^^"
    | _ -> failwith "Unknown tile line type."
  else if Board.mem cord brd then
    match line with
    | "top" -> vertical_line_merge brd (fst cord) (snd cord - 1)
    (*Lazy implementation need to account for objects on tile later/remove
      barriers between walls*)
    | "row1" -> fst (Board.find cord brd).sprite
    | "row2" -> snd (Board.find cord brd).sprite
    | "bottom" -> "-----"
    | _ -> failwith "Unknown tile line type."
  else "     "

(**[horizontal_line_merge] is the function handling merging
   horizontally-connected tiles visually during printing. Either it outputs a
   "|", indicating that the tiles should have visual separation, or another
   one-long string, indicating that the tile should be merged using the string
   as the separation between.*)
let horizontal_line_merge brd x y =
  if false then "|"
  else if (not (Board.mem (x, y) brd)) || not (Board.mem (x - 1, y) brd) then
    "|"
  else
    let left = Board.find (x, y) brd in
    let right = Board.find (x - 1, y) brd in
    if left.t_type != right.t_type then "|"
    else
      match left.t_type with
      | Wall -> "#"
      | Finish | Void -> " "
      | Vacant -> "·"

let has_neighboring brd x y =
  (Board.mem (x, y) brd && (Board.find (x, y) brd).t_type != Void)
  || (Board.mem (x + 1, y) brd && (Board.find (x + 1, y) brd).t_type != Void)
  || (Board.mem (x, y + 1) brd && (Board.find (x, y + 1) brd).t_type != Void)
  || Board.mem (x + 1, y + 1) brd
     && (Board.find (x + 1, y + 1) brd).t_type != Void

let get_corner_piece brd x y =
  let top_left =
    if Board.mem (x, y) brd then (Board.find (x, y) brd).t_type else Void
  in
  let top_right =
    if Board.mem (x + 1, y) brd then (Board.find (x + 1, y) brd).t_type
    else Void
  in
  let bottom_left =
    if Board.mem (x, y + 1) brd then (Board.find (x, y + 1) brd).t_type
    else Void
  in
  let bottom_right =
    if Board.mem (x + 1, y + 1) brd then (Board.find (x + 1, y + 1) brd).t_type
    else Void
  in
  if
    top_left != Void && top_right != Void && bottom_left = Void
    && bottom_right = Void
  then "^"
  else if
    top_left = top_right && bottom_left = bottom_right && top_left = bottom_left
  then
    match top_left with
    | Void | Vacant | Finish -> " "
    | Wall -> "#"
  else
    let needs_up = top_left != top_right in
    let needs_right = top_right != bottom_right in
    let needs_down = bottom_right != bottom_left in
    let needs_left = bottom_left != top_left in
    match (needs_up, needs_right, needs_down, needs_left) with
    | false, false, false, false -> " "
    | false, false, true, true -> "┐"
    | false, true, false, true -> "-"
    | false, true, true, false -> "┌"
    | false, true, true, true -> "┬"
    | true, false, false, true -> "┘"
    | true, false, true, false -> "|"
    | true, false, true, true -> "┤"
    | true, true, false, false -> "└"
    | true, true, false, true -> "┴"
    | true, true, true, false -> "├"
    | true, true, true, true -> "+"
    | _ -> " "

(**[helper_combo] is the helper function for printable_board_from_list used to
   help delimit spacing issues printing tiles bigger than 1*)
let helper_combo output brd x min_x max_x y min_y max_y player line =
  let player_present = player.position = (x, y) in
  let enemy_present = Board.mem (x, y) !enemy_map in
  let t_void = is_void brd (x, y - 1) in
  let b_void = is_void brd (x, y + 1) in
  let l_void = is_void brd (x - 1, y) in
  (* let r_void = is_void brd (x + 1, y) in *)
  let c_void = is_void brd (x, y) in
  let line_index =
    match line with
    | "top" -> 0
    | "row1" -> 1
    | "row2" -> 2
    | "bottom" -> 3
    | _ -> failwith "Invalid line type"
  in
  let index = (abs (y - min_y) * 3) + line_index in
  let is_mid = line_index = 1 || line_index = 2 in
  let left_border =
    if x = min_x then
      if c_void then if t_void || line_index > 0 then " " else "└"
      else if is_mid then
        if (Board.find (x, y) brd).t_type == Vacant then "?" else "|"
      else if line_index = 0 then get_corner_piece brd (x - 1) (y - 1)
      else if not b_void then get_corner_piece brd (x - 1) y
      else "└"
    else if is_mid && ((not c_void) || not l_void) then
      horizontal_line_merge brd x y
    else if line_index = 0 then
      if y > min_y then get_corner_piece brd (x - 1) (y - 1)
      else if c_void then if l_void then " " else "┐"
      else if l_void then "┌"
      else get_corner_piece brd (x - 1) (y - 1)
    else if y = max_y && line_index = 3 then
      let suggested = get_corner_piece brd (x - 1) y in
      if suggested != "^" then suggested
      else if c_void then if l_void then " " else "┘"
      else if l_void then "└"
      else if
        (Board.find (x, y) brd).t_type == (Board.find (x - 1, y) brd).t_type
      then "-"
      else "┴"
    else " "
  in
  let right_border =
    if x < max_x then ""
    else if c_void then if line_index > 0 || t_void then "" else "┘"
    else if is_mid then
      if (Board.find (x, y) brd).t_type == Vacant then "?" else "|"
    else if line_index = 0 then get_corner_piece brd x (y - 1)
    else if y = max_y then if b_void then "┘" else "┤"
    else " "
  in
  let tile_text =
    if y = min_y && line_index = 0 && ((not c_void) || not t_void) then
      if (Board.find (x, y) brd).t_type == Vacant then "--?--" else "-----"
    else if y = max_y && line_index = 3 && not c_void then
      if (Board.find (x, y) brd).t_type == Vacant then "--?--" else "-----"
    else
      match
        (player_present, enemy_present, c_void, t_void, b_void, line_index)
      with
      | true, _, _, _, _, 1 -> fst (Player.get_sprite player)
      | true, _, _, _, _, 2 -> snd (Player.get_sprite player)
      | _, true, _, _, _, 1 ->
          Board.find (x, y) !enemy_map |> Entity.get_sprite |> fst
      | _, true, _, _, _, 2 ->
          Board.find (x, y) !enemy_map |> Entity.get_sprite |> snd
      | _, _, true, true, _, 0 -> "     "
      | _, _, true, _, true, 3 -> "     "
      | _ -> text_from_tile brd (x, y) line
  in
  output.(index) <- output.(index) ^ left_border ^ tile_text ^ right_border

(**[printable_board_from_list] given a board, is a string list that can be
   iterated through and printed out on the main screen*)
let printable_board_of_list brd max_cord min_cord player =
  let max_x = fst max_cord in
  let min_x = fst min_cord in
  let max_y = snd max_cord in
  let min_y = snd min_cord in
  let output = Array.make (((max_y - min_y + 1) * 3) + 1) "" in
  for y = min_y to max_y do
    for x = min_x to max_x do
      List.iter
        (helper_combo output brd x min_x max_x y min_y max_y player)
        [ "top"; "row1"; "row2" ];
      if y = max_y then
        helper_combo output brd x min_x max_x y min_y max_y player "bottom"
    done
  done;
  Array.to_list output

let display_board ?(player = create_player_basic ~vR:50 (0, 0)) brd =
  let max_cord = fst (Board.max_binding brd) in
  let min_cord = fst (Board.min_binding brd) in
  printable_board_of_list brd max_cord min_cord player

let get_seen_board (brd : 'a board) (plyr : Player.t) : 'a board =
  let px, py = plyr.position in
  let seen_board = ref Board.empty in
  for x = -plyr.visionRadius to plyr.visionRadius do
    for y = -plyr.visionRadius to plyr.visionRadius do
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
      | Some x -> x.t_type = Vacant || x.t_type = Finish)
  | Down -> (
      match Board.find_opt (px, py + 1) brd with
      | None -> false
      | Some x -> x.t_type = Vacant || x.t_type = Finish)
  | Right -> (
      match Board.find_opt (px + 1, py) brd with
      | None -> false
      | Some x -> x.t_type = Vacant || x.t_type = Finish)
  | Left -> (
      match Board.find_opt (px - 1, py) brd with
      | None -> false
      | Some x -> x.t_type = Vacant || x.t_type = Finish)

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

let spawn_enemy position enemy_type =
  enemy_map :=
    Board.add position (Entity.make_enemy ~position enemy_type) !enemy_map

(* *choose action based on player position? *)
let enemy_choose_action enemy (p_x, p_y) =
  let position = Entity.get_position enemy in
  let x_diff = (position |> fst) - p_x in
  let y_diff = (position |> snd) - p_y in
  let direction =
    if abs x_diff > abs y_diff && x_diff > 0 then Left
    else if abs x_diff > abs y_diff && x_diff < 0 then Right
    else if abs y_diff > abs x_diff && y_diff > 0 then Down
    else Up
  in
  if abs x_diff + abs y_diff < Entity.get_range enemy then (
    let projectile_position =
      match direction with
      | Left -> ((position |> fst) - 1, position |> snd)
      | Right -> ((position |> fst) + 1, position |> snd)
      | Down -> (position |> fst, (position |> snd) - 1)
      | Up -> (position |> fst, (position |> snd) + 1)
    in
    create_projectile_map :=
      Board.add projectile_position
        (Entity.shoot direction enemy)
        !create_projectile_map;
    enemy)
  else Entity.move enemy direction

let do_enemy_actions brd player =
  let new_enemy_map = ref Board.empty in
  Board.iter
    (fun old_coor enemy ->
      let updated_enemy = enemy_choose_action enemy player.position in
      let tile =
        match Board.find_opt (Entity.get_position updated_enemy) brd with
        | None -> false
        | Some x -> x.t_type = Vacant || x.t_type = Finish
      in
      if tile then
        new_enemy_map :=
          Board.add
            (Entity.get_position updated_enemy)
            updated_enemy !new_enemy_map
      else
        new_enemy_map :=
          Board.add (Entity.get_position enemy) enemy !new_enemy_map)
    !enemy_map;
  enemy_map := !new_enemy_map

let do_projectile_actions proj_brd brd =
  let new_projectile_map = ref Board.empty in
  Board.iter
    (fun position projectile ->
      let new_projectile = tick_projectile projectile in
      if
        match Board.find_opt (get_position new_projectile) brd with
        | Some t -> t.t_type <> Wall
        | None -> true
      then
        new_projectile_map :=
          Board.add
            (get_position new_projectile)
            new_projectile !new_projectile_map
      else ())
    !proj_brd;
  proj_brd := !new_projectile_map
