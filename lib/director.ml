open Assets.Level
open Assets.Entitymap
open Assets.Projectilemap
open Utilities.Tile
open Utilities.Utility
include Utilities.Board

type t = {
  board : Assets.Level.board;
  enemies : Assets.Entitymap.t ref;
  projectiles : Assets.Projectilemap.t ref;
  player : Entities.Player.t ref;
}

let create_director location =
  {
    player = ref (Entities.Player.create_player_basic (0, 0));
    board = Assets.Level.create_board location;
    projectiles = Assets.Projectilemap.create_projectile_map;
    enemies = ref Assets.Entitymap.enemy_map;
  }

(**[vertical_line_merge] is the function handling merging vertically-connected
   tiles visually during printing. Either it outputs a "-----", indicating that
   the tiles should have visual separation, or another five-long string,
   indicating that the tile should be merged using the string as the separation
   between.*)
let vertical_line_merge (brd : Assets.Level.board) x y =
  if false then "-----"
  else if (not (has_tile (x, y) brd)) || not (has_tile (x, y + 1) brd) then
    "-----"
  else
    let left = find_tile (x, y) brd in
    let below = find_tile (x, y + 1) brd in
    if left.t_type != below.t_type then "-----"
    else
      match left.t_type with
      | Wall -> "#####"
      | Finish | Void -> "     "
      | Vacant -> "·····"

(**[text_from_tile] is the text repr of either the top boundary, first or second
   row, or bottom boundary depended on flag passed in*)
let text_from_tile (brd : Assets.Level.board) (cord : coordinate) line =
  if is_void brd cord then
    match line with
    | "bottom" -> " --- "
    | "row1" | "row2" -> "     "
    | "top" -> if is_void brd (fst cord, snd cord - 1) then "     " else "^^^^^"
    | _ -> failwith "Unknown tile line type."
  else if has_tile cord brd then
    match line with
    | "top" -> vertical_line_merge brd (fst cord) (snd cord - 1)
    (*Lazy implementation need to account for objects on tile later/remove
      barriers between walls*)
    | "row1" -> fst (find_tile cord brd).sprite
    | "row2" -> snd (find_tile cord brd).sprite
    | "bottom" -> "-----"
    | _ -> failwith "Unknown tile line type."
  else "     "

(**[horizontal_line_merge] is the function handling merging
   horizontally-connected tiles visually during printing. Either it outputs a
   "|", indicating that the tiles should have visual separation, or another
   one-long string, indicating that the tile should be merged using the string
   as the separation between.*)
let horizontal_line_merge (brd : Assets.Level.board) x y =
  if false then "|"
  else if (not (has_tile (x, y) brd)) || not (has_tile (x - 1, y) brd) then "|"
  else
    let left = find_tile (x, y) brd in
    let right = find_tile (x - 1, y) brd in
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

let get_corner_piece (brd : Assets.Level.board) x y =
  let top_left =
    if has_tile (x, y) brd then (find_tile (x, y) brd).t_type else Void
  in
  let top_right =
    if has_tile (x + 1, y) brd then (find_tile (x + 1, y) brd).t_type else Void
  in
  let bottom_left =
    if has_tile (x, y + 1) brd then (find_tile (x, y + 1) brd).t_type else Void
  in
  let bottom_right =
    if has_tile (x + 1, y + 1) brd then (find_tile (x + 1, y + 1) brd).t_type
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
let helper_combo output dir x min_x max_x y min_y max_y line =
  let player_present = !(dir.player).position = (x, y) in
  let enemy_present = has_enemy (x, y) !(dir.enemies) in
  let t_void = is_void dir.board (x, y - 1) in
  let b_void = is_void dir.board (x, y + 1) in
  let l_void = is_void dir.board (x - 1, y) in
  (* let r_void = is_void brd (x + 1, y) in *)
  let c_void = is_void dir.board (x, y) in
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
        if (find_tile (x, y) dir.board).t_type == Vacant then "?" else "|"
      else if line_index = 0 then get_corner_piece dir.board (x - 1) (y - 1)
      else if not b_void then get_corner_piece dir.board (x - 1) y
      else "└"
    else if is_mid && ((not c_void) || not l_void) then
      horizontal_line_merge dir.board x y
    else if line_index = 0 then
      if y > min_y then get_corner_piece dir.board (x - 1) (y - 1)
      else if c_void then if l_void then " " else "┐"
      else if l_void then "┌"
      else get_corner_piece dir.board (x - 1) (y - 1)
    else if y = max_y && line_index = 3 then
      let suggested = get_corner_piece dir.board (x - 1) y in
      if suggested != "^" then suggested
      else if c_void then if l_void then " " else "┘"
      else if l_void then "└"
      else if
        (find_tile (x, y) dir.board).t_type
        == (find_tile (x - 1, y) dir.board).t_type
      then "-"
      else "┴"
    else " "
  in
  let right_border =
    if x < max_x then ""
    else if c_void then if line_index > 0 || t_void then "" else "┘"
    else if is_mid then
      if (find_tile (x, y) dir.board).t_type == Vacant then "?" else "|"
    else if line_index = 0 then get_corner_piece dir.board x (y - 1)
    else if y = max_y then if b_void then "┘" else "┤"
    else " "
  in
  let tile_text =
    if y = min_y && line_index = 0 && ((not c_void) || not t_void) then
      if (find_tile (x, y) dir.board).t_type == Vacant then "--?--" else "-----"
    else if y = max_y && line_index = 3 && not c_void then
      if (find_tile (x, y) dir.board).t_type == Vacant then "--?--" else "-----"
    else
      match
        (player_present, enemy_present, c_void, t_void, b_void, line_index)
      with
      | true, _, _, _, _, 1 -> fst (Entities.Player.get_sprite !(dir.player))
      | true, _, _, _, _, 2 -> snd (Entities.Player.get_sprite !(dir.player))
      | _, true, _, _, _, 1 ->
          find_enemy (x, y) !(dir.enemies) |> Entities.Entity.get_sprite |> fst
      | _, true, _, _, _, 2 ->
          find_enemy (x, y) !(dir.enemies) |> Entities.Entity.get_sprite |> snd
      | _, _, true, true, _, 0 -> "     "
      | _, _, true, _, true, 3 -> "     "
      | _ -> text_from_tile dir.board (x, y) line
  in
  output.(index) <- output.(index) ^ left_border ^ tile_text ^ right_border

(**[printable_board_from_list] given a board, is a string list that can be
   iterated through and printed out on the main screen*)
let printable_board_of_list dir max_cord min_cord =
  let max_x = fst max_cord in
  let min_x = fst min_cord in
  let max_y = snd max_cord in
  let min_y = snd min_cord in
  let output = Array.make (((max_y - min_y + 1) * 3) + 1) "" in
  for y = min_y to max_y do
    for x = min_x to max_x do
      List.iter
        (helper_combo output dir x min_x max_x y min_y max_y)
        [ "top"; "row1"; "row2" ];
      if y = max_y then
        helper_combo output dir x min_x max_x y min_y max_y "bottom"
    done
  done;
  Array.to_list output

let display_board dir =
  let max_cord =
    ( fst !(dir.player).position + !(dir.player).visionRadius,
      snd !(dir.player).position + !(dir.player).visionRadius )
  in
  let min_cord =
    ( fst !(dir.player).position - !(dir.player).visionRadius,
      snd !(dir.player).position - !(dir.player).visionRadius )
  in
  printable_board_of_list dir max_cord min_cord

let spawn_enemy dir coor e_type =
  Assets.Entitymap.spawn_enemy !(dir.enemies) coor e_type

let move direction dir =
  dir.player := Assets.Level.move direction !(dir.player) dir.board

let do_projectile_actions dir =
  Assets.Projectilemap.do_projectile_actions dir.projectiles dir.board

let do_enemy_actions dir =
  Assets.Entitymap.do_enemy_actions dir.board !(dir.player)

let player_position dir = !(dir.player).position
