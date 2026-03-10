open OUnit2

let tests =
"test suite for my-dsl"
>::: [
( "explode" >:: fun _ ->
assert_equal 10 10 );

]
let _ = run_test_tt_main tests