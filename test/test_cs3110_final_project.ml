open OUnit2
(**[ex_tests] is a placeholder list of tests to demonstrate how we should merge our test suites.*)
let ex_tests =
  "Example Test List" >::: [ ("a trivial test" >:: fun _ -> assert_equal 0 0) ]

(**[tests] is the cumulation of all of our written tests. Please make a list of
   your tests, then append it in tests.*)
let tests = ex_tests

let _ = run_test_tt_main tests
