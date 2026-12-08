open OUnit2
open Arith.Ds
open Arith.Interp

(* A few test cases *)
let tests = [
  "int"  >:: (fun _ -> assert_equal (Ok 22) (interp "22"));
  "add"  >:: (fun _ -> assert_equal (Ok 22) (interp "11+11"));
  "adds" >:: (fun _ -> assert_equal (Ok 22) (interp "(10+1)+(5+6)"));
  "avg"  >:: (fun _ -> assert_equal (Ok 4) (interp "avg(3,4,5)"));
  "avg nested" >:: (fun _ -> assert_equal (Ok 2) (interp "avg(1+1, abs(0-3), 1)"));
  "avg error" >:: (fun _ -> assert_equal (Error "Division by zero") (interp "avg(1, 1/0)"))
]

let _ = run_test_tt_main ("suite" >::: tests)
