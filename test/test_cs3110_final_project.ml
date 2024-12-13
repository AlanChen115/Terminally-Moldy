open OUnit2
open Game
open Utilities.Tile
open Entities.Player
open Entities.Gun
open Assets.Level
open Entities.Entity
open Utilities.Utility
open QCheck
open Entities.Projectile
open Director
open Assets.Entitymap
open Assets.Projectilemap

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

let string_list_of_string string = List.of_seq (String.to_seq string)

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
  let dir = Director.create_director map_location "Sample map name" in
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

(**[ex_tests] is a placeholder list of tests to demonstrate how we should merge
   our test suites.*)

let test_player = Entities.Player.create_player_basic ~vR:2 (0, 0)
let test_room = Assets.Level.create_board "../data/levels/testroom.csv"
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
      | Up -> (x, y - 1)
      | Down -> (x, y + 1))
    (0, 0) dirlist
  = Entities.Entity.get_position entity

(*creates tests for entity movement*)
let test_entity_movement =
  QCheck2.Test.make ~count:100
    ~name:"Random movement of entity checks if position is correct"
    random_movement_intlist check_correct_position

let coordinate_printer (x, y) = Printf.sprintf "(%d, %d)" x y

let entity_tests =
  "Tests for entity module"
  >::: [
         ( "get_sprite check" >:: fun _ ->
           assert_equal
             ("(≧▽≦)", "(≧▽≦)")
             Entities.Entity.(get_sprite (make_enemy 0))
             ~printer:(fun x -> (x |> fst) ^ "," ^ (x |> snd)) );
         ( "get_position check" >:: fun _ ->
           assert_equal (1, 1)
             Entities.Entity.(
               make_enemy ~position:(1, 1) ~direction:Down 0 |> get_position)
             ~printer:coordinate_printer );
         ( "basic movement check" >:: fun _ ->
           assert_equal (1, 0)
             Entities.Entity.(move (make_enemy 0) Right |> get_position)
             ~printer:coordinate_printer );
       ]

let rec make_dir_list list =
  match list with
  | [] -> []
  | h :: t ->
      (match h with
      | 'w' -> Up
      | 'a' -> Down
      | 's' -> Left
      | 'd' -> Right
      | _ -> failwith "not possible")
      :: make_dir_list t

let move_around entity list =
  Entities.Entity.(
    List.fold_left (fun entity dir -> move entity dir) entity list
    |> get_position)

let shoot_around entity =
  let dir0 =
    Director.create_director "../data/levels/farmhouse.csv" "farmhouse"
  in
  let board = create_board "../data/levels/farmhouse.csv" in
  Entities.Entity.(
    List.iter
      (fun x ->
        get_projectilemap_ref dir0 :=
          add_projectile !(get_projectilemap_ref dir0) (shoot x entity);
        Assets.Projectilemap.do_projectile_actions
          (get_projectilemap_ref dir0)
          board)
      [ Left; Up; Right; Down ]);

  as_list !(get_projectilemap_ref dir0)

let specific_enemy_tests =
  "Tests for the movement operation of the entity"
  >::: [
         ( "moss1 shoot test, all 4 projectiles in same starting space because \
            shoots relative to planned move and only 1 movment"
         >:: fun _ ->
           assert_equal
             [ (3, 3) ]
             (List.map
                (fun x -> Entities.Projectile.get_position x)
                (shoot_around (Entities.Entity.make_enemy 0 ~position:(3, 3))))
             ~printer:string_of_int_pair_list );
         ( "moss2 test" >:: fun _ ->
           assert_equal (0, 0)
             (move_around
                (Entities.Entity.make_enemy 1)
                (make_dir_list (string_list_of_string "aaawwwdddsss")))
             ~printer:coordinate_printer );
         ( "moss2 shoot test" >:: fun _ ->
           assert_equal (0, 0)
             Entities.Entity.(
               shoot Up (make_enemy 1) |> Entities.Projectile.get_position) );
         ( "Ranged test" >:: fun _ ->
           assert_equal (0, 0)
             (move_around
                (Entities.Entity.make_enemy 2)
                (make_dir_list (string_list_of_string "aaaawwwwddddssss")))
             ~printer:coordinate_printer );
         ( "Ranged shoot test" >:: fun _ ->
           assert_equal (0, 0)
             Entities.Entity.(
               shoot Up (make_enemy 2) |> Entities.Projectile.get_position)
             ~printer:coordinate_printer );
       ]

let test_projectile =
  "test projectile functions"
  >::: [
         ( "tick projectile" >:: fun _ ->
           assert_equal
             [ (3, 0); (0, 2); (0, -4) ]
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
let dir = Director.create_director "../data/levels/testroom3.csv" "testroom3"
let _ = Director.spawn_enemy dir (0, 1) 0
let spawn = spawn_enemies ()

let dir2 =
  Director.create_director "../data/levels/truehallofdaedalus.csv"
    "True Hall of Daedalus"

let test_director =
  "tests functions in the director and related compilation units"
  >::: [
         ( "test spawn enemy" >:: fun _ ->
           assert_equal true
             (Assets.Entitymap.has_enemy (0, 1) Director.(get_entitymap dir))
             ~printer:(fun x -> string_of_bool x) );
         ( "test display board" >:: fun _ ->
           assert_equal
             (comma_removed_csv "../data/correctprintable.csv")
             ((List.map (fun str ->
                   String.map (fun c -> if c = ' ' then 'S' else c) str))
                (Director.display_board_without_hud dir))
             ~printer:(fun x ->
               List.fold_right (fun x acc -> x ^ "\n" ^ acc) x "") );
         ( "test display board w/ hud" >:: fun _ ->
           assert_equal
             (comma_removed_csv "../data/correctprintablewithhud.csv")
             ((List.map (fun str ->
                   String.map
                     (fun c ->
                       if c = ' ' then 'S' else if c = ',' then 'C' else c)
                     str))
                (Director.display_board dir))
             ~printer:(fun x ->
               List.fold_right (fun x acc -> x ^ "\n" ^ acc) x "") );
         ( "test display board w/ hud + projectile + altered health + bullets \
            fired. "
         >:: fun _ ->
           let dir42345 =
             Director.create_director "../data/levels/truehallofdaedalus.csv"
               "True Hall of Daedalus"
           in
           (Director.get_player dir42345).health <- 4;
           let proj = Entities.Projectile.create_projectile () in
           Director.spawn_projectile proj dir42345;
           Director.fire_gun dir42345 "Pistol";
           Director.fire_gun dir42345 "Cannon";
           assert_equal
             (comma_removed_csv "../data/printingwhudwtestbars.csv")
             ((List.map (fun str ->
                   String.map
                     (fun c ->
                       if c = ' ' then 'S' else if c = ',' then 'C' else c)
                     str))
                (Director.display_board dir42345))
             ~printer:(fun x ->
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
             (rotate dir [ Left; Up; Right; Down ])
             ~printer:(fun x ->
               string_of_list
                 (List.map (fun (x, y) -> Printf.sprintf "(%s,%s)" x y) x)) );
         ( "test player movement" >:: fun _ ->
           assert_equal (0, 0)
             (player_movement dir
                (make_dir_list (string_list_of_string "aaawwwdddsss"));
              Director.player_position dir)
             ~printer:coordinate_printer );
       ]

let dir3 = Director.create_director "../data/levels/testroom3.csv" "testroom3"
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
                   (make_dir_list (string_list_of_string "aaawwwdddsss"));
                 Director.get_entitymap dir3)
             |> Entities.Entity.get_position)
             ~printer:coordinate_printer );
       ]

let dir4 = Director.create_director "../data/levels/testroom4.csv" "testroom4"
let dir5 = Director.create_director "../data/levels/testroom4.csv" "testroom4"
let board = create_board "../data/levels/testroom4.csv"

let dummy_projectile_map =
  List.iter
    (fun director ->
      Director.move Right director;
      Director.fire_gun director "Pistol";
      Assets.Projectilemap.do_projectile_actions
        (get_projectilemap_ref director)
        board;
      update_gun_states director;
      Director.fire_gun director "Pistol";
      Assets.Projectilemap.do_projectile_actions
        (get_projectilemap_ref director)
        board;
      update_gun_states director;
      Director.fire_gun director "Cannon";
      Director.fire_gun director "Cannon";
      Assets.Projectilemap.do_projectile_actions
        (get_projectilemap_ref director)
        board;
      Assets.Projectilemap.do_projectile_actions
        (get_projectilemap_ref director)
        board;
      update_gun_states director)
    [ dir4; dir5 ];
  !(get_projectilemap_ref dir4)

(* let x = List.map (fun x -> print_endline (string_of_int (fst (get_position
   x)) ^ string_of_int (snd (get_position x)))) (as_list
   dummy_projectile_map) *)

let projectile_map_test_p1 =
  "Tests the projectile board"
  >::: [
         ( "Ensure that all movment there are projectiles in the following \
            locations, indicating that one hit a wall and all moved and total \
            count is two. "
         >:: fun _ ->
           assert_equal
             [ (3, 0); (2, 0) ]
             (List.map (fun x -> get_position x) (as_list dummy_projectile_map))
             ~printer:string_of_int_pair_list );
         ( "Ensures the cannon did not fire when it was empty" >:: fun _ ->
           assert_bool "the cannon shot while empty"
             (not (has_projectile (1, 0) dummy_projectile_map)) );
         ( "Check projectile on 3,0 is of pistol category" >:: fun _ ->
           assert_bool "the pistol projectile is of a different sprite"
             (">"
             = get_sprite (List.hd (get_projectile (3, 0) dummy_projectile_map))
             ) );
         ( "Check projectile on 2,0 is of cannon category" >:: fun _ ->
           assert_bool "the cannon projectile is of a different sprite"
             ("o"
             = get_sprite (List.hd (get_projectile (2, 0) dummy_projectile_map))
             ) );
         ( "Check pistol is state idle" >:: fun _ ->
           assert_bool "the pistol is not of idle state"
             (Pistol.Idle = Pistol.get_state (dir4 |> get_player).hand_gun) );
         ( "Check pistol has 4 ammp" >:: fun _ ->
           assert_bool "the pistol does not have 4 ammo"
             (4 = Pistol.get_ammo_count (dir4 |> get_player).hand_gun) );
         ( "Check pistol has clipsize still 6" >:: fun _ ->
           assert_bool "the pistol does not have 4 ammo"
             (6 = Pistol.get_clip_size (dir4 |> get_player).hand_gun) );
         ( "Check cannon is state empty" >:: fun _ ->
           assert_bool "the cannon is not of empty state"
             (Cannon.Empty = Cannon.get_state (dir4 |> get_player).secondary) );
         ( "Check Cannon has 0 ammo" >:: fun _ ->
           assert_bool "the cannon does not have 0 ammo"
             (0 = Cannon.get_ammo_count (dir4 |> get_player).secondary) );
       ]

let projectile_map_test_p2 =
  Director.reload_gun dir5 "Pistol";
  Director.reload_gun dir5 "Cannon";
  Assets.Projectilemap.do_projectile_actions (get_projectilemap_ref dir5) board;
  update_gun_states dir5;
  update_gun_states dir5;
  let dummy_projectile_map = !(get_projectilemap_ref dir5) in
  "Tests the projectile board after some movemnt and gun reloading"
  >::: [
         ( "Ensure that after round of movment again there is no stray \
            projectile"
         >:: fun _ ->
           assert_bool "there is a projectile present on 2,0"
             (not (has_projectile (2, 0) dummy_projectile_map)) );
         ( "Check pistol is state idle" >:: fun _ ->
           assert_bool "the pistol is not of idle state"
             (Pistol.Idle = Pistol.get_state (dir5 |> get_player).hand_gun) );
         ( "Check pistol has 6 ammp after correctly reloading" >:: fun _ ->
           assert_bool "the pistol does not have 6 ammo"
             (6 = Pistol.get_ammo_count (dir5 |> get_player).hand_gun) );
         ( "Check cannon is state reloading" >:: fun _ ->
           assert_bool "the pistol is not of idle state"
             (Cannon.Reloading = Cannon.get_state (dir5 |> get_player).secondary)
         );
         ( "Read cannon reload timer to make sure its on track to reload"
         >:: fun _ ->
           assert_bool "the cannon reload timer is off"
             ((4, 2) = Cannon.get_reload_time (dir5 |> get_player).secondary) );
         ( "Check projectile on 3,0 is of cannon category" >:: fun _ ->
           assert_bool "the cannon projectile is of a different sprite"
             ("o"
             = get_sprite
                 (match get_projectile_opt (3, 0) dummy_projectile_map with
                 | None -> failwith "error getting projectile"
                 | Some x -> List.hd x)) );
       ]

let dir6 = Director.create_director "../data/levels/testroom5.csv" "testroom5"
let board = create_board "../data/levels/testroom5.csv"

let dummy_projectile_map =
  Director.spawn_enemy dir6 (0, 2) 1;
  Director.spawn_enemy dir6 (6, 1) 2;
  (Director.get_player dir6).health <- 3;
  List.iter
    (fun x -> move x dir6)
    (make_dir_list (string_list_of_string "aaaaaddddd"));
  Director.fire_gun dir6 "Pistol";
  Director.fire_gun dir6 "Cannon";
  Director.fire_gun dir6 "Pistol";
  Director.fire_gun dir6 "Pistol";
  Director.spawn_enemies

let test_printing =
  "test more printing"
  >::: [
         ( "test display board" >:: fun _ ->
           assert_equal
             (comma_removed_csv "../data/extensive_correctprintable.csv")
             ((List.map (fun str ->
                   String.map
                     (fun c ->
                       if c = ' ' then 'S' else if c = ',' then 'C' else c)
                     str))
                (Director.display_board dir6))
             ~printer:(fun x ->
               List.fold_right (fun x acc -> x ^ "\n" ^ acc) x "") );
       ]

let collisions_dir =
  let coll_dir = create_director "../data/levels/testroom.csv" "Test" in
  spawn_projectile
    (create_projectile ~position:(4, 0) ~velocity:(1, Left) ())
    coll_dir;
  spawn_projectile
    (create_projectile ~position:(player_position coll_dir) ~velocity:(1, Left)
       ())
    coll_dir;
  Director.spawn_enemy coll_dir (4, 0) 1;
  collisions coll_dir;
  coll_dir

let collisions_test =
  "Tests for collisions"
  >::: [
         ( "Makes sure all dead" >:: fun _ ->
           assert_equal 0 (enemy_count collisions_dir) ~printer:string_of_int );
       ]

let mutated_enemy =
  let enemy = make_enemy 0 in
  let () = mutate enemy 2 1 in
  enemy

let mutant_test =
  "Test Mutation"
  >::: [
         ( "Make sure mutated enemy has right health" >:: fun _ ->
           assert_equal 3 (get_health mutated_enemy) ~printer:string_of_int );
         ( "Make sure mutated enemy has right damaage" >:: fun _ ->
           assert_equal 2
             (Entities.Entity.get_damage mutated_enemy)
             ~printer:string_of_int );
       ]

let tests =
  [
    entity_tests;
    specific_enemy_tests;
    test_projectile;
    test_director;
    player_tests;
    enemy_action_test;
    projectile_map_test_p1;
    projectile_map_test_p2;
    collisions_test;
    mutant_test;
    test_printing;
  ]

let _ = List.iter run_test_tt_main tests
let () = QCheck_runner.run_tests_main [ test_entity_movement ]
