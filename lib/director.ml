open Assets.Level
open Assets.Entitymap
open Assets.Projectilemap
open Utilities.Tile
open Utilities.Utility
open Terminal
open Entities.Projectile
open Entities.Gun
include Utilities.Board

exception Dead of int

type t = {
  board : Assets.Level.board;
  enemies : Assets.Entitymap.t ref;
  projectiles : Assets.Projectilemap.t ref;
  player : Entities.Player.t ref;
  enemy_count : int ref;
  killed : int ref;
  level_name : string;
}

let create_director file_path level_name =
  {
    player = ref (Entities.Player.create_player_basic (0, 0));
    board = Assets.Level.create_board file_path;
    projectiles = ref Assets.Projectilemap.create_projectile_map;
    enemies = ref Assets.Entitymap.enemy_map;
    enemy_count = ref 0;
    killed = ref 0;
    level_name;
  }

(** Helper function to repeat a [str]ing [rep]eat times. *)
let rec repeat_string str rep =
  if rep <= 0 then "" else str ^ repeat_string str (rep - 1)

let single_vertical_line = "│"
let single_horizontal_line = "─"
let five_horizontal_line = repeat_string single_horizontal_line 5

(** Helper function to find how wide a given character is in bytes given the
    first byte's code.*)
let find_character_byte_width c =
  if c land 0b10000000 = 0 then 1
  else if c land 0b11100000 = 0b11000000 then 2
  else if c land 0b11110000 = 0b11100000 then 3
  else if c land 0b11111000 = 0b11110000 then 4
  else failwith "invalid char input into byte width finder."

(** Helper function to get the real length (characters, not bytes) for a given
    [str]ing.*)
let get_real_length str =
  let rec loop i =
    if i = String.length str then 0
    else
      let c = Char.code str.[i] in
      let len = find_character_byte_width c in
      1 + loop (i + len)
  in
  loop 0

(** Helper function to grab a substring from a given [str]ing in the range
    starting from [l] and taking [n_chars] characters. Drop-in replacement for
    String.sub, which fails for uneven-width characters. *)
let grab_real_substring str l n_chars =
  if l < 0 || n_chars < 0 then
    failwith
      ("Attempted to grab a substring of '" ^ str ^ "' from " ^ string_of_int l
     ^ " with " ^ string_of_int n_chars ^ " characters. Invalid range.")
  else if n_chars = 0 then ""
  else
    let r = l + n_chars in
    let rec grab_internal i char_index =
      if char_index >= r then ""
      else if i >= String.length str then
        failwith
          ("Attempted to grab a substring of '" ^ str ^ "' from "
         ^ string_of_int l ^ " to " ^ string_of_int r
         ^ ". String wasn't long enough.")
      else
        let width = find_character_byte_width (Char.code str.[i]) in
        let from_cur = if char_index < l then "" else String.sub str i width in
        from_cur ^ grab_internal (i + width) (char_index + 1)
    in
    grab_internal 0 0

(** Helper function to overwrite a section of a [str] starting from [pos] to be
    [section].*)
let overwrite str section pos =
  if get_real_length section + pos > get_real_length str then
    failwith
      ("Failed to overwrite a string. Length: "
      ^ string_of_int (get_real_length str)
      ^ ", with arguments sl: "
      ^ string_of_int (get_real_length section)
      ^ " and pos: " ^ string_of_int pos ^ ".")
  else
    grab_real_substring str 0 pos
    ^ section
    ^ grab_real_substring str
        (get_real_length section + pos)
        (get_real_length str - get_real_length section - pos)

(**[vertical_line_merge] is the function handling merging vertically-connected
   tiles visually during printing. Either it outputs a "-----", indicating that
   the tiles should have visual separation, or another five-long string,
   indicating that the tile should be merged using the string as the separation
   between.*)
let vertical_line_merge (brd : Assets.Level.board) x y =
  if false then five_horizontal_line
  else if (not (has_tile (x, y) brd)) || not (has_tile (x, y + 1) brd) then
    five_horizontal_line
  else
    let left = find_tile (x, y) brd in
    let below = find_tile (x, y + 1) brd in
    if left.t_type != below.t_type then five_horizontal_line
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
    | "bottom" -> "     "
    | "row1" | "row2" -> "     "
    | "top" ->
        if is_void brd (fst cord, snd cord - 1) then "     "
        else five_horizontal_line
    | _ -> failwith "Unknown tile line type."
  else if has_tile cord brd then
    match line with
    | "top" -> vertical_line_merge brd (fst cord) (snd cord - 1)
    (*Lazy implementation need to account for objects on tile later/remove
      barriers between walls*)
    | "row1" -> fst (find_tile cord brd).sprite
    | "row2" -> snd (find_tile cord brd).sprite
    | "bottom" -> five_horizontal_line
    | _ -> failwith "Unknown tile line type."
  else "     "

(**[horizontal_line_merge] is the function handling merging
   horizontally-connected tiles visually during printing. Either it outputs a
   "|", indicating that the tiles should have visual separation, or another
   one-long string, indicating that the tile should be merged using the string
   as the separation between.*)
let horizontal_line_merge (brd : Assets.Level.board) x y =
  if false then single_vertical_line
  else if (not (has_tile (x, y) brd)) || not (has_tile (x - 1, y) brd) then
    single_vertical_line
  else
    let left = find_tile (x, y) brd in
    let right = find_tile (x - 1, y) brd in
    if left.t_type != right.t_type then single_vertical_line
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
  then single_horizontal_line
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
    | false, true, false, true -> single_horizontal_line
    | false, true, true, false -> "┌"
    | false, true, true, true -> "┬"
    | true, false, false, true -> "┘"
    | true, false, true, false -> single_vertical_line
    | true, false, true, true -> "┤"
    | true, true, false, false -> "└"
    | true, true, false, true -> "┴"
    | true, true, true, false -> "├"
    | true, true, true, true -> "┼"
    | _ -> " "

(**[helper_combo] is the helper function for printable_board_from_list used to
   help delimit spacing issues printing tiles bigger than 1*)
let helper_combo output dir x min_x max_x y min_y max_y line =
  let player_present = !(dir.player).position = (x, y) in
  let enemy_present = has_enemy (x, y) !(dir.enemies) in
  let projs =
    Assets.Projectilemap.get_projectile_opt (x, y) !(dir.projectiles)
  in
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
        if (find_tile (x, y) dir.board).t_type == Vacant then "?"
        else single_vertical_line
      else if line_index = 0 then
        if y > min_y then
          if c_void then "└"
          else if t_void then "┌"
          else if
            (find_tile (x, y) dir.board).t_type
            == (find_tile (x, y - 1) dir.board).t_type
          then single_vertical_line
          else "├"
        else "┌"
      else "└"
    else if is_mid && ((not c_void) || not l_void) then
      horizontal_line_merge dir.board x y
    else if line_index = 0 then
      if y > min_y then get_corner_piece dir.board (x - 1) (y - 1)
      else if c_void then if l_void then " " else "┐"
      else if l_void then "┌"
      else if
        (find_tile (x, y) dir.board).t_type
        == (find_tile (x - 1, y) dir.board).t_type
      then single_horizontal_line
      else "┬"
    else if y = max_y && line_index = 3 then
      if c_void then if l_void then " " else "┘"
      else if l_void then "└"
      else if
        (find_tile (x, y) dir.board).t_type
        == (find_tile (x - 1, y) dir.board).t_type
      then single_horizontal_line
      else "┴"
    else " "
  in
  let right_border =
    if x < max_x then ""
    else if y = min_y && line_index = 0 then if c_void then " " else "┐"
    else if c_void then if line_index > 0 || t_void then "" else "┘"
    else if is_mid then
      if (find_tile (x, y) dir.board).t_type == Vacant then "?"
      else single_vertical_line
    else if line_index = 0 then
      if t_void then "┐"
      else if c_void then "┘"
      else if
        (find_tile (x, y) dir.board).t_type
        == (find_tile (x, y - 1) dir.board).t_type
      then single_vertical_line
      else "┤"
    else if y = max_y then if b_void then "┘" else "┘"
    else " "
  in
  let tile_text =
    if y = min_y && line_index = 0 && ((not c_void) || not t_void) then
      if (find_tile (x, y) dir.board).t_type == Vacant then "──?──"
      else five_horizontal_line
    else if y = max_y && line_index = 3 && not c_void then
      if (find_tile (x, y) dir.board).t_type == Vacant then "──?──"
      else five_horizontal_line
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
  let with_proj =
    if line_index != 1 || player_present then tile_text
    else
      match projs with
      | None -> tile_text
      | Some lis ->
          if List.length lis = 0 then tile_text
          else if List.length lis > 1 then overwrite tile_text "×" 2
          else
            overwrite tile_text (Entities.Projectile.get_sprite (List.hd lis)) 2
  in

  output.(index) <- output.(index) ^ left_border ^ with_proj ^ right_border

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
  output

(** Helper function to pad out all strings in an [input] string array to be of a
    certain [width]. uses spaces.*)
let pad_to_width input width =
  Array.map
    (fun str -> str ^ String.make (width - get_real_length str) ' ')
    input

(** Builds a 'health bar', given the [health] amount, [max_health], and output
    [width] *)
let build_health_bar health max_health width key =
  if health = 0 then
    if width <= 1 then repeat_string " " width
    else
      (if key = "top" then "┌" else "└")
      ^ repeat_string single_horizontal_line (width - 2)
      ^ if key = "top" then "┐" else "┘"
  else
    let body = if key = "top" then "▄" else "▀" in
    let fraction = float_of_int health /. float_of_int max_health in
    let actual_covered = fraction *. float_of_int width in
    let full_blocks = int_of_float (floor actual_covered) in
    let main_section = repeat_string body full_blocks in
    if full_blocks = width then main_section
    else
      let middle =
        repeat_string single_horizontal_line (width - full_blocks - 1)
      in
      let right = if key = "top" then "┐" else "┘" in
      main_section ^ middle ^ right

(** Builds a rectangle on the right side of the board to make space for a hud.*)
let build_maximal_rect board_view =
  let right_space = 29 in
  let standard_line =
    single_vertical_line
    ^ String.make (right_space - 2) ' '
    ^ single_vertical_line
  in
  let empty_rect = Array.make (Array.length board_view) "" in
  ();
  empty_rect.(0) <-
    "┌" ^ repeat_string single_horizontal_line (right_space - 2) ^ "┐";
  empty_rect.(Array.length board_view - 1) <-
    "└" ^ repeat_string single_horizontal_line (right_space - 2) ^ "┘";
  for row = 1 to Array.length board_view - 2 do
    empty_rect.(row) <- standard_line
  done;
  empty_rect

(** A function to write directly to the hud. Accepts the [board], a [line_num]
    (0-indexed, where 0 is the first initially-blank line), and the string to
    write with. Fails if the [str] is unable to be written to the desired
    location. Accepts an [alignment] from 'left', 'right', or 'center'. Also
    accepts a [padding] argument, which is ignored if centering the [str]. If
    centering, the left-middle is chosen to tiebreak.*)
let write_direct_align hud str line_num align padding =
  if line_num < 0 || line_num > Array.length hud - 2 then
    failwith "Line number out of range for hud write."
  else if padding < 0 && align != "center" then
    failwith "Expected non-negative hud write padding."
  else
    let padded_string =
      (if align = "left" then repeat_string " " padding else "")
      ^ str
      ^ if align = "right" then repeat_string " " padding else ""
    in
    let available_space = get_real_length hud.(line_num + 1) - 2 in
    if available_space < get_real_length padded_string then
      failwith
        (str
       ^ " is too wide to be written to the hud. Attempted to write it to line "
        ^ string_of_int (line_num + 1)
        ^ ", which is longer than the "
        ^ string_of_int available_space
        ^ " characters available on the line. The input string is "
        ^ string_of_int (get_real_length str)
        ^ " long.")
    else
      let write_pos =
        match align with
        | "left" -> 1
        | "right" ->
            get_real_length hud.(line_num + 1)
            - get_real_length padded_string
            - 1
        | "center" -> 1 + ((available_space - get_real_length padded_string) / 2)
        | x ->
            failwith
              (x ^ " is an unknown alignment type for writing to the hud.")
      in
      hud.(line_num + 1) <- overwrite hud.(line_num + 1) padded_string write_pos;
      ()

(** A function to write directly to the hud. Accepts the [board], a [line_num]
    (0-indexed, where 0 is the first initially-blank line), and the string to
    write with. Fails if the [str] is unable to be written to the desired
    0-indexed [write_pos].*)
let write_direct_position hud str line_num write_pos =
  if line_num < 0 || line_num >= Array.length hud - 1 then
    failwith "Line number out of range for hud write."
  else if
    write_pos < 0
    || get_real_length hud.(0) - 2 < write_pos + get_real_length str
  then failwith "Invalid hud write pos during direct write."
  else hud.(line_num + 1) <- overwrite hud.(line_num + 1) str (write_pos + 1);
  ()

(** Horizontally joins two string arrays [left] and [right].*)
let join_horizontal left right =
  if Array.length left != Array.length right then
    failwith "Attempted to join arrays of different length."
  else
    let joined = Array.make (Array.length left) "" in
    for row = 0 to Array.length joined - 1 do
      joined.(row) <- left.(row) ^ right.(row)
    done;
    joined

(** A helper function to generate and tack a hud onto the [raw] board view.*)
let tack_hud raw dir =
  let board_main = pad_to_width raw 60 in
  let hud = build_maximal_rect board_main in
  let player = !(dir.player) in
  let last_gun_type_fired = player.last_fired_weapon in
  let full_hud_width = get_real_length hud.(0) in
  let top_of_gun_info = 12 in
  ();
  for row = top_of_gun_info + 1 to Array.length hud - 2 do
    write_direct_align hud single_vertical_line (row - 1) "center" 0
  done;
  hud.(Array.length hud - 1) <-
    overwrite hud.(Array.length hud - 1) "┴" (full_hud_width / 2);
  hud.(top_of_gun_info + 2) <-
    overwrite
      (overwrite
         hud.(top_of_gun_info + 2)
         (repeat_string single_horizontal_line (full_hud_width - 2))
         1)
      "┼" (full_hud_width / 2);
  hud.(top_of_gun_info + 2) <-
    "├"
    ^ grab_real_substring hud.(top_of_gun_info + 2) 1 (full_hud_width - 2)
    ^ "┤";
  hud.(top_of_gun_info) <-
    "├"
    ^ overwrite
        (repeat_string single_horizontal_line (full_hud_width - 2))
        "┬"
        ((full_hud_width / 2) - 1)
    ^ "┤";
  hud.(top_of_gun_info + 1) <- overwrite hud.(top_of_gun_info + 1) "Pistol" 2;
  hud.(top_of_gun_info + 1) <- overwrite hud.(top_of_gun_info + 1) "Cannon" 16;
  hud.(top_of_gun_info + 1) <-
    (let pos = if last_gun_type_fired = 1 then 12 else full_hud_width - 3 in
     overwrite hud.(top_of_gun_info + 1) "*" pos);
  write_direct_position hud "__,____" (top_of_gun_info + 2) 3;
  write_direct_position hud " / ,#.---\"" (top_of_gun_info + 3) 1;
  write_direct_position hud "!/" (top_of_gun_info + 4) 1;
  write_direct_position hud " _?____" (top_of_gun_info + 2) 15;
  write_direct_position hud "/ ||  ||8 *" (top_of_gun_info + 3) 15;
  write_direct_position hud "\\_||__||8* " (top_of_gun_info + 4) 15;
  write_direct_position hud " \\(-'" (top_of_gun_info + 5) 15;
  if 15 + get_real_length dir.level_name < full_hud_width then
    write_direct_align hud ("Now playing: " ^ dir.level_name) 0 "center" 0
  else if 11 + get_real_length dir.level_name < full_hud_width then
    write_direct_align hud ("Playing: " ^ dir.level_name) 0 "center" 0
  else write_direct_align hud dir.level_name 0 "center" 0;
  hud.(2) <-
    "├" ^ repeat_string single_horizontal_line (full_hud_width - 2) ^ "┤";
  write_direct_align hud
    ("Health: "
    ^ string_of_int !(dir.player).health
    ^ "/"
    ^ string_of_int Entities.Player.max_player_health)
    2 "center" 0;
  write_direct_align hud
    (build_health_bar !(dir.player).health Entities.Player.max_player_health 19
       "top")
    3 "center" 0;
  write_direct_align hud
    (build_health_bar !(dir.player).health Entities.Player.max_player_health 19
       "bottom")
    4 "center" 0;
  hud.(6) <-
    "├" ^ repeat_string single_horizontal_line (full_hud_width - 2) ^ "┤";
  write_direct_align hud
    ("Enemies Killed: " ^ string_of_int !(dir.killed))
    6 "center" 0;
  hud.(8) <-
    "├" ^ repeat_string single_horizontal_line (full_hud_width - 2) ^ "┤";
  write_direct_align hud
    ("Kill Streak: " ^ string_of_int !(dir.player).kill_streak)
    8 "center" 0;
  hud.(10) <-
    "├" ^ repeat_string single_horizontal_line (full_hud_width - 2) ^ "┤";
  let until_regen = 10 - (!(dir.killed) mod 10) in
  write_direct_align hud
    (string_of_int until_regen ^ " kills until regen")
    10 "center" 0;
  hud.(top_of_gun_info + 7) <-
    overwrite
      (overwrite
         hud.(top_of_gun_info + 2)
         (repeat_string single_horizontal_line (full_hud_width - 2))
         1)
      "┼" (full_hud_width / 2);
  let pistol = player.hand_gun in
  let cannon = player.secondary in
  ();
  write_direct_align hud
    ("Ammo: "
    ^ string_of_int (Pistol.get_ammo_count pistol)
    ^ "/"
    ^ string_of_int (Pistol.get_clip_size pistol))
    (top_of_gun_info + 7) "left" 2;

  write_direct_position hud
    ("Ammo: "
    ^ string_of_int (Cannon.get_ammo_count cannon)
    ^ "/"
    ^ string_of_int (Cannon.get_clip_size cannon))
    (top_of_gun_info + 7) 16;
  write_direct_position hud
    (build_health_bar
       (Pistol.get_ammo_count pistol)
       (Pistol.get_clip_size pistol)
       11 "top")
    20 1;
  write_direct_position hud
    (build_health_bar
       (Pistol.get_ammo_count pistol)
       (Pistol.get_clip_size pistol)
       11 "bottom")
    21 1;
  write_direct_position hud
    (build_health_bar
       (Cannon.get_ammo_count cannon)
       (Cannon.get_clip_size cannon)
       11 "top")
    20 15;
  write_direct_position hud
    (build_health_bar
       (Cannon.get_ammo_count cannon)
       (Cannon.get_clip_size cannon)
       11 "bottom")
    21 15;
  hud.(23) <-
    overwrite
      (overwrite hud.(23)
         (repeat_string single_horizontal_line (full_hud_width - 2))
         1)
      "┼" (full_hud_width / 2);
  hud.(23) <- "├" ^ grab_real_substring hud.(23) 1 (full_hud_width - 2) ^ "┤";
  let pistol_status_text =
    match Pistol.get_state pistol with
    | Reloading ->
        "Wait "
        ^ string_of_int (snd (Pistol.get_reload_time pistol) - 1)
        ^ "secs."
    | Empty -> "Empty!"
    | Idle | Fired -> "Ready."
  in
  let cannon_status_text =
    match Cannon.get_state cannon with
    | Reloading ->
        "Wait "
        ^ string_of_int (snd (Cannon.get_reload_time cannon) - 1)
        ^ " secs"
    | Empty -> "Empty!"
    | Idle | Fired -> "Ready."
  in
  ();
  write_direct_position hud pistol_status_text 24 1;
  write_direct_position hud cannon_status_text 24 15;
  join_horizontal board_main hud
(* ┼ ┬ *)

let max_seen_cord dir =
  ( fst !(dir.player).position + !(dir.player).visionRadius,
    snd !(dir.player).position + !(dir.player).visionRadius )

let min_seen_cord dir =
  ( fst !(dir.player).position - !(dir.player).visionRadius,
    snd !(dir.player).position - !(dir.player).visionRadius )

let display_board dir =
  Array.to_list
    (tack_hud
       (printable_board_of_list dir (max_seen_cord dir) (min_seen_cord dir))
       dir)

let display_board_without_hud dir =
  Array.to_list
    (printable_board_of_list dir (max_seen_cord dir) (min_seen_cord dir))

let get_entitymap dir = !(dir.enemies)
let get_projectilemap_ref dir = dir.projectiles

let spawn_enemy dir coor e_type =
  dir.enemies := Assets.Entitymap.spawn_enemy !(dir.enemies) coor e_type

let spawn_enemies () =
  let count = ref 4 in
  fun dir ->
    count := 1 + !count;
    if !count mod 5 = 0 then (
      let max_enemy_count = 10 + (!(dir.killed) / 10) in
      let found_tiles = ref [] in
      let current_enemy_count () =
        Assets.Entitymap.enemy_number !(dir.enemies)
      in

      let spawn_amount =
        try
          Random.int_in_range ~min:1
            ~max:(max_enemy_count - current_enemy_count ())
        with invalid_arg -> -1
      in
      let spawnable_cord (x, y) _ =
        if
          x - (max_seen_cord dir |> fst) < 0
          && x - (min_seen_cord dir |> fst) > 0
        then false
        else if
          y - (max_seen_cord dir |> snd) < 0
          && y - (min_seen_cord dir |> snd) > 0
        then false
        else true
      in
      let spawnable_tile cord =
        match Utilities.Tile.(Assets.Level.find_tile cord dir.board).t_type with
        | Wall | Void -> false
        | Finish | Vacant -> true
      in
      let not_already_occupied cord =
        not (Assets.Entitymap.has_enemy cord !(dir.enemies))
      in
      let largest_cord_tile = Assets.Level.largest_tile dir.board in
      let generate_random_tile () =
        ( Random.int (largest_cord_tile |> fst |> fst),
          Random.int (largest_cord_tile |> fst |> snd) )
      in
      let rec check_tile () =
        let current_tile = generate_random_tile () in
        if
          try spawnable_tile current_tile
          with Not_found ->
            false
            && spawnable_cord current_tile ()
            && not_already_occupied current_tile
        then found_tiles := current_tile :: !found_tiles
        else check_tile ()
      in
      for amount_spawned = 1 to spawn_amount do
        check_tile ()
      done;
      List.iter
        (fun x -> spawn_enemy dir x (Random.int_in_range ~min:1 ~max:2))
        !found_tiles)

let move direction dir =
  dir.player := Assets.Level.move direction !(dir.player) dir.board

let fire_gun dir gun_type =
  let new_player, projectiles = Assets.Level.fire_gun !(dir.player) gun_type in
  dir.player := new_player;
  dir.player :=
    {
      !(dir.player) with
      last_fired_weapon =
        (match gun_type with
        | "Pistol" -> 1
        | _ -> 2);
    };
  List.iter
    (fun x ->
      dir.projectiles :=
        Assets.Projectilemap.add_projectile !(dir.projectiles) x)
    projectiles

let reload_gun dir = function
  | "Pistol" ->
      dir.player :=
        {
          !(dir.player) with
          hand_gun = Entities.Gun.Pistol.reload_gun !(dir.player).hand_gun;
        }
  | "Cannon" ->
      dir.player :=
        {
          !(dir.player) with
          secondary = Entities.Gun.Cannon.reload_gun !(dir.player).secondary;
        }
  | _ -> failwith "unknown gun attempted to reload"

let do_projectile_actions dir =
  Assets.Projectilemap.do_projectile_actions dir.projectiles dir.board

let do_enemy_actions dir =
  dir.enemies :=
    Assets.Entitymap.do_enemy_actions dir.board dir.projectiles !(dir.player)
      !(dir.enemies);
  if !(dir.player).health <= 0 then raise (Dead !(dir.killed)) else ()

let update_gun_states dir =
  dir.player :=
    {
      !(dir.player) with
      hand_gun = Pistol.tick_gun !(dir.player).hand_gun;
      secondary = Cannon.tick_gun !(dir.player).secondary;
    }

let player_position dir = !(dir.player).position
let get_player dir = !(dir.player)
let get_board dir = dir.board
let kill_streak dir = !(dir.player).kill_streak

let kill_projectile_helper dir projectile_position projectile =
  dir.projectiles :=
    remove_projectile projectile_position (get_direction projectile)
      !(dir.projectiles)

let collisions dir =
  let present_projectiles = as_list !(dir.projectiles) in
  List.iter
    (fun x ->
      let projectile_position = get_position x in
      if
        has_enemy projectile_position !(dir.enemies)
        || projectile_position = player_position dir
      then
        match find_enemy_opt projectile_position !(dir.enemies) with
        | None ->
            if not (List.mem (get_sprite x) [ "o"; ">"; "v"; "<"; "^" ]) then (
              !(dir.player).health <- !(dir.player).health - get_damage x;
              !(dir.player).kill_streak <- 0;
              kill_projectile_helper dir projectile_position x)
        | Some enemy ->
            if List.mem (get_sprite x) [ "o"; ">"; "v"; "<"; "^" ] then (
              Entities.Entity.take_damage
                (Entities.Projectile.get_damage x)
                enemy;
              kill_projectile_helper dir projectile_position x);

            if Entities.Entity.get_health enemy <= 0 then (
              dir.killed := !(dir.killed) + 1;
              !(dir.player).kill_streak <- !(dir.player).kill_streak + 1;
              if !(dir.killed) mod 10 = 0 && !(dir.player).health < 7 then
                !(dir.player).health <- !(dir.player).health + 1;
              dir.enemies := remove_enemy projectile_position !(dir.enemies)))
    present_projectiles

let get_entitymap dir = !(dir.enemies)
let enemy_count dir = enemy_number !(dir.enemies)
let killed_count dir = !(dir.killed)
let health dir = !(dir.player).health

let spawn_projectile p dir =
  dir.projectiles := add_projectile !(dir.projectiles) p

let mutants dir = mutant_number !(dir.enemies)
