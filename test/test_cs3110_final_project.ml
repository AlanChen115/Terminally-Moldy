open OUnit2
open Game
open Utilities.Tile
open Entities.Player
open Assets.Level
open Entities.Entity
open Utilities.Utility
open QCheck
open Entities.Projectile
open Director
open Assets.Entitymap

(**[empty_tile] is a vacant tile created for testing. *)
let empty_tile = create_tile "V"

(**[wall_tile] is a wall tile created for testing. *)
let wall_tile = Utilities.Tile.create_tile "W"

(**[string_of_list] is the string reper of [lst]*)
let rec string_of_list lst = "[" ^ String.concat "; " lst ^ "]"

let string_of_int_pair_list lst =
  let formatted_pairs =
    List.map (fun (x, y) -> Printf.sprintf "(%d, %d)" x y) lst
  in
  string_of_list formatted_pairs

(**[comma_removed_csv] is the [csv_location] in lines with the commas removed*)
let comma_removed_csv csv_location =
  let loaded_file = List.flatten (Csv.load csv_location) in
  let split_file = List.map (fun x -> String.split_on_char ',' x) loaded_file in
  List.flatten split_file

(**[count_characters_in_string_list] helper function that counts the number of
   [char] in a given [str_list]*)
let count_characters_in_string_list char str_list =
  List.fold_left
    (fun acc line -> acc + (List.length (String.split_on_char char line) - 1))
    0 str_list

(**[end2end_count_board_test] is an end to end test comparing the actual [char]
   in the board printout with an expected number from the [csv_location]*)
let end2end_count_board_test name csv_location char =
  let printout_equiv =
    match char with
    | 'W' -> '#'
    | 'V' -> '\xb7'
    | _ -> failwith "unknown char in end2end_count_board_test"
  in
  name >:: fun _ ->
  let expected_count =
    count_characters_in_string_list char (comma_removed_csv csv_location)
  in
  let actual_count =
    count_characters_in_string_list printout_equiv
      (Director.display_board (Director.create_director csv_location))
  in
  let player_modif_for_empty = if char = 'V' then 10 else 0 in
  (* *10 for 10 symbols per tile on an empty map *)
  assert_equal
    ((expected_count * 10) - player_modif_for_empty)
    actual_count ~printer:string_of_int

(**[movement_check] is the check that given a random [map_code] it generates the
   map then for [n] movments the player moves around, then ensures they are not
   on a void tile*)
let movement_check (map_code, n) =
  let map_location =
    match map_code with
    | 1 -> "../data/levels/testroom.csv"
    | 2 -> "../data/levels/testroom2.csv"
    | 3 -> "../data/levels/testroom3.csv"
    | 4 -> "../data/levels/hallofdaedalus.csv"
    | 5 -> "../data/levels/truehallofdaedalus.csv"
    | _ -> "../data/levels/thebridge.csv"
  in
  let dir = Director.create_director map_location in
  for i = 0 to n do
    let direc =
      match Random.int_in_range ~min:1 ~max:4 with
      | 1 -> Utilities.Utility.Up
      | 2 -> Utilities.Utility.Right
      | 3 -> Utilities.Utility.Down
      | _ -> Utilities.Utility.Left
    in
    Director.move direc dir
  done;
  match
    get_tile (Director.get_player dir).position (Director.get_board dir)
  with
  | Some tile -> tile.t_type != Void
  | None -> false

let test_movement =
  Random.self_init ();

  let gen = tup2 (1 -- 6) (1 -- 1000) in
  Test.make ~count:20000
    ~name:
      "Checks that one a random map, moving some amount of directions, the \
       player is on a valid spot"
    gen movement_check

(**[tile_tests] is the list of all test cases created for tile. *)
let tile_tests =
  "Tile Test List"
  >::: [
         ( "Empty Tile Correct Contents" >:: fun _ ->
           let _ = assert_equal Utilities.Tile.Vacant empty_tile.t_type in
           assert_equal ("·····", "·····") empty_tile.sprite );
         ( "Wall Tile Correct Contents" >:: fun _ ->
           let _ = assert_equal Utilities.Tile.Wall wall_tile.t_type in
           assert_equal ("#####", "#####") wall_tile.sprite );
         (*need to compile below tests for readbiltiy later*)
         end2end_count_board_test "testroom 'W' " "../data/levels/testroom.csv"
           'W';
         end2end_count_board_test "testroom2 'W' "
           "../data/levels/testroom2.csv" 'W';
         end2end_count_board_test "testroom3 'W' "
           "../data/levels/testroom3.csv" 'W';
         end2end_count_board_test "thebridge 'W' "
           "../data/levels/thebridge.csv" 'W';
         end2end_count_board_test "truehallofdaedalus 'W' "
           "../data/levels/truehallofdaedalus.csv" 'W';
         end2end_count_board_test "testroom 'V' " "../data/levels/testroom.csv"
           'V';
         end2end_count_board_test "testroom2 'V' "
           "../data/levels/testroom2.csv" 'V';
         end2end_count_board_test "testroom3 'V' "
           "../data/levels/testroom3.csv" 'V';
         end2end_count_board_test "thebridge 'V' "
           "../data/levels/thebridge.csv" 'V';
         end2end_count_board_test "truehallofdaedalus 'V' "
           "../data/levels/truehallofdaedalus.csv" 'V';
       ]

(**[ex_tests] is a placeholder list of tests to demonstrate how we should merge
   our test suites.*)
let ex_tests =
  "Example Test List" >::: [ ("a trivial test" >:: fun _ -> assert_equal 0 0) ]

(**[tests] is the cumulation of all of our written tests. Please make a list of
   your tests, then put it in the list of test suites. .*)

let test_player = Entities.Player.create_player_basic ~vR:2 (0, 0)
let test_room = Assets.Level.create_board "../data/levels/testroom.csv"
let tests = [ ex_tests; tile_tests ]
(* let _ = List.iter run_test_tt_main tests let () =
   QCheck_runner.run_tests_main [ test_movement ] *)

(*Randome list of ints between 0 and 3*)
let random_movement_intlist =
  QCheck2.Gen.(list_size (int_bound 100) (int_bound 3))

(*checks to see if the movement of the entity is correct*)
let check_correct_position list =
  let rec random_movement_dirlist list =
    match list with
    | [] -> []
    | 0 :: t -> Up :: random_movement_dirlist t
    | 1 :: t -> Down :: random_movement_dirlist t
    | 2 :: t -> Left :: random_movement_dirlist t
    | 3 :: t -> Right :: random_movement_dirlist t
    | _ -> failwith "not possible"
  in
  let dirlist = random_movement_dirlist list in
  let entity =
    List.fold_left
      (fun entity dir -> Entities.Entity.move entity dir)
      (make_enemy 0) dirlist
  in

  List.fold_left
    (fun (x, y) dir ->
      match dir with
      | Left -> (x - 1, y)
      | Right -> (x + 1, y)
      | Up -> (x, y + 1)
      | Down -> (x, y - 1))
    (0, 0) dirlist
  = Entities.Entity.get_position entity

(*creates tests for entity movement*)
let test_entity_movement =
  QCheck2.Test.make ~count:100
    ~name:"Random movement of entity checks if position is correct"
    random_movement_intlist check_correct_position

let entity_tests =
  "Tests for entity module"
  >::: [
         ( "get_sprite check" >:: fun _ ->
           assert_equal
             ("(≧▽≦)", "(≧▽≦)")
             Entities.Entity.(get_sprite (make_enemy 0)) );
         ( "get_position check" >:: fun _ ->
           assert_equal (1, 1)
             Entities.Entity.(
               make_enemy ~position:(1, 1) ~direction:Down 0 |> get_position) );
         ( "basic movement check" >:: fun _ ->
           assert_equal (1, 0)
             Entities.Entity.(move (make_enemy 0) Right |> get_position)
             ~printer:(fun x ->
               (x |> fst |> string_of_int) ^ (x |> snd |> string_of_int)) );
       ]

let rec make_dir_list list =
  match list with
  | [] -> []
  | h :: t ->
      (match h with
      | "w" -> Up
      | "a" -> Down
      | "s" -> Left
      | "d" -> Right
      | _ -> failwith "not possible")
      :: make_dir_list t

let move_around entity list =
  Entities.Entity.(
    List.fold_left (fun entity dir -> move entity dir) entity list
    |> get_position)

let shoot_around entity =
  Entities.Entity.(
    List.fold_left
      (fun acc x -> shoot x entity :: acc)
      [] [ Left; Up; Right; Down ])

let specific_enemy_tests =
  "Tests for the movement operation of the entity"
  >::: [
         ( "moss1 shoot test" >:: fun _ ->
           assert_equal
             [ (0, -1); (1, 0); (0, 1); (-1, 0) ]
             (List.map
                (fun x -> Entities.Projectile.get_position x)
                (shoot_around (Entities.Entity.make_enemy 0))) );
         ( "moss2 test" >:: fun _ ->
           assert_equal (0, 0)
             (move_around
                (Entities.Entity.make_enemy 1)
                (make_dir_list
                   [
                     "a"; "a"; "a"; "w"; "w"; "w"; "d"; "d"; "d"; "s"; "s"; "s";
                   ])) );
         ( "moss2 shoot test" >:: fun _ ->
           assert_equal (0, 1)
             Entities.Entity.(
               shoot Up (make_enemy 1) |> Entities.Projectile.get_position) );
         ( "Ranged test" >:: fun _ ->
           assert_equal (0, 0)
             (move_around
                (Entities.Entity.make_enemy 2)
                (make_dir_list
                   [
                     "a";
                     "a";
                     "a";
                     "a";
                     "w";
                     "w";
                     "w";
                     "w";
                     "d";
                     "d";
                     "d";
                     "d";
                     "s";
                     "s";
                     "s";
                     "s";
                   ])) );
         ( "Ranged shoot test" >:: fun _ ->
           assert_equal (0, 1)
             Entities.Entity.(
               shoot Up (make_enemy 2) |> Entities.Projectile.get_position) );
       ]

let test_projectile =
  "test projectile functions"
  >::: [
         ( "tick projectile" >:: fun _ ->
           assert_equal
             [ (0, 1); (3, 0); (0, -1); (-3, 0) ]
             Entities.Projectile.(
               List.map get_position
                 (List.map tick_projectile
                    Entities.Entity.(make_enemy 2 |> shoot_around)))
             ~printer:string_of_int_pair_list );
         ( "get sprite" >:: fun _ ->
           assert_equal ">"
             Entities.Projectile.(create_projectile () |> get_sprite)
             ~printer:(fun x -> x) );
       ]

(*idk about these tests probably need to be changed to be more efficient*)
let dir = Director.create_director "../data/levels/testroom3.csv"
let _ = Director.spawn_enemy dir (0, 1) 0

let correct_printable =
  [
    "                                                      ";
    "                                                      ";
    "                                                      ";
    "                                                      ";
    "                                                      ";
    "                                                      ";
    "                                                      ";
    "                                                      ";
    "                                                      ";
    "                                                      ";
    "                                                      ";
    "                                                      ";
    "                        ┌------------------------------";
    "                        | |^| ························?";
    "                        | /-\\ ························?";
    "                        |·····┌^^^^^┐·····┌^^^^^^^^^^^┘";
    "                        |(≧▽≦)|     |·····|           ";
    "                        |(≧▽≦)|     |·····|           ";
    "                        |·····└-----┘·····├-----------┐";
    "                        |·················|###########|";
    "                        |·················|###########|";
    "                        |·····┌^^^^^^^^^^^+-----------┴";
    "                        |·····|           |···········?";
    "                        |·····|           |···········?";
    "                        └^^^^^┘           └^^^^^^^^^^^┘";
    "                                                      ";
    "                                                      ";
    "                                                      ";
  ]

let spawn = spawn_enemies ()
let dir2 = Director.create_director "../data/levels/truehallofdaedalus.csv"

let test_director =
  "tests functions in the director and related compilation units"
  >::: [
         ( "test spawn enemy" >:: fun _ ->
           assert_equal true
             (Assets.Entitymap.has_enemy (0, 1) Director.(get_entitymap dir)) );
         ( "test display board" >:: fun _ ->
           assert_equal correct_printable
             (Director.display_board_without_hud dir) ~printer:(fun x ->
               List.fold_right (fun x acc -> x ^ "\n" ^ acc) x "") );
         ( "test enemy spawn limit" >:: fun _ ->
           assert_equal 10
             (for i = 0 to 100 do
                spawn dir2
              done;
              Assets.Entitymap.enemy_number (Director.get_entitymap dir2))
             ~printer:(fun x -> string_of_int x) );
       ]

let rotate dir list =
  List.fold_left
    (fun acc x ->
      (Director.(
         move x dir;
         dir |> get_player)
      |> Entities.Player.get_sprite)
      :: acc)
    [] list

let player_movement dir list = List.iter (fun x -> Director.move x dir) list

let player_tests =
  "tests the player functions"
  >::: [
         ( "test player sprite" >:: fun _ ->
           assert_equal
             [
               (" \\-/ ", " |v| ");
               (" \\__\\", " /--/");
               (" |^| ", " /-\\ ");
               ("/__/ ", "\\--\\ ");
             ]
             (rotate dir [ Left; Up; Right; Down ]) );
         ( "test player movement" >:: fun _ ->
           assert_equal (0, 0)
             (player_movement dir
                (make_dir_list
                   [
                     "a"; "a"; "a"; "w"; "w"; "w"; "d"; "d"; "d"; "s"; "s"; "s";
                   ]);
              Director.player_position dir) );
       ]

let dir3 = Director.create_director "../data/levels/testroom3.csv"
let _ = Director.spawn_enemy dir3 (0, 0) 0
let printing x = List.fold_right (fun x acc -> x ^ "\n" ^ acc) x ""

let player_movement_with_enemy dir3 list =
  List.iter
    (fun x ->
      Director.move x dir3;
      Director.do_enemy_actions dir3)
    list

let enemy_action_test =
  "tests the enemy actions"
  >::: [
         ( "does a run small run through of player movement and sees how the \
            entity reacts"
         >:: fun _ ->
           assert_equal (0, 0)
             (Assets.Entitymap.find_enemy (0, 0)
                (player_movement_with_enemy dir3
                   (make_dir_list
                      [
                        "a";
                        "a";
                        "a";
                        "w";
                        "w";
                        "w";
                        "d";
                        "d";
                        "d";
                        "s";
                        "s";
                        "s";
                      ]);
                 Director.get_entitymap dir3)
             |> Entities.Entity.get_position)
             ~printer:(fun x ->
               string_of_int (x |> fst) ^ string_of_int (x |> snd)) );
       ]

let tests =
  [
    entity_tests;
    specific_enemy_tests;
    test_projectile;
    test_director;
    player_tests;
    enemy_action_test;
  ]

let _ = List.iter run_test_tt_main tests
let () = QCheck_runner.run_tests_main [ test_entity_movement ]
