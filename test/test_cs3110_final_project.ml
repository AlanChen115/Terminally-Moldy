open OUnit2
open Cs3110_final_project.Tile
open Cs3110_final_project.Player

(**[empty_tile] is a vacant tile created for testing. *)
let empty_tile = Cs3110_final_project.Tile.create_tile "V"

(**[wall_tile] is a wall tile created for testing. *)
let wall_tile = Cs3110_final_project.Tile.create_tile "W"

(**[tile_tests] is the list of all test cases created for tile. *)
let tile_tests =
  "Tile Test List"
  >::: [
         ( "Empty Tile Correct Contents" >:: fun _ ->
           let _ =
             assert_equal Cs3110_final_project.Tile.Vacant empty_tile.t_type
           in
           assert_equal ("     ", "     ") empty_tile.sprite );
         ( "Wall Tile Correct Contents" >:: fun _ ->
           let _ =
             assert_equal Cs3110_final_project.Tile.Wall wall_tile.t_type
           in
           assert_equal ("#####", "#####") wall_tile.sprite );
       ]

(**[ex_tests] is a placeholder list of tests to demonstrate how we should merge
   our test suites.*)
let ex_tests =
  "Example Test List" >::: [ ("a trivial test" >:: fun _ -> assert_equal 0 0) ]

(**[tests] is the cumulation of all of our written tests. Please make a list of
   your tests, then put it in the list of test suites. .*)

let test_player = Cs3110_final_project.Player.create_player_basic ~vR:2 (0, 0)

let test_room =
  Cs3110_final_project.Level.create_board "../data/levels/testroom.csv"

let tests = [ ex_tests; tile_tests ]
let _ = List.iter run_test_tt_main tests
