open Verified_sat

(* Helper function to convert list-based clauses to set-based *)
let clause_set_of_lists (lists : literal list list) : formula =
  Verified_sat.formula_of_list lists

(* Basic SAT solver tests with simple formulas *)

let%expect_test "satisfiable single clause" =
  let clauses = clause_set_of_lists [ [ Pos 0 ] ] in
  (let result = clauses |> dp in
   print_endline (show_sresult result));
  [%expect {| Verified_sat.Sat |}]

let%expect_test "unsatisfiable contradictory unit clauses" =
  let clauses = clause_set_of_lists [ [ Pos 0 ]; [ Neg 0 ] ] in
  (let result = clauses |> dp in
   print_endline (show_sresult result));
  [%expect {| Verified_sat.Unsat |}]

let%expect_test "satisfiable two variable formula" =
  let clauses = clause_set_of_lists [ [ Pos 0; Pos 1 ]; [ Neg 0; Pos 1 ] ] in
  (let result = clauses |> dp in
   print_endline (show_sresult result));
  [%expect {| Verified_sat.Sat |}]

let%expect_test "empty clause set is satisfiable" =
  let clauses = clause_set_of_lists [] in
  (let result = clauses |> dp in
   print_endline (show_sresult result));
  [%expect {| Verified_sat.Sat |}]

let%expect_test "pure literal elimination test" =
  let clauses =
    clause_set_of_lists [ [ Pos 0; Pos 1 ]; [ Pos 0; Neg 2 ]; [ Pos 1; Neg 2 ] ]
  in
  (let result = clauses |> dp in
   print_endline (show_sresult result));
  [%expect {| Verified_sat.Sat |}]

let%expect_test "unit propagation creates satisfiable result" =
  let clauses =
    clause_set_of_lists [ [ Pos 0 ]; [ Neg 0; Pos 1 ]; [ Neg 0; Neg 1; Pos 2 ] ]
  in
  (let result = clauses |> dp in
   print_endline (show_sresult result));
  [%expect {| Verified_sat.Sat |}]

let%expect_test "small unsatisfiable formula" =
  let clauses =
    clause_set_of_lists
      [ [ Pos 0; Pos 1 ]; [ Neg 0; Pos 1 ]; [ Pos 0; Neg 1 ]; [ Neg 0; Neg 1 ] ]
  in
  (let result = clauses |> dp in
   print_endline (show_sresult result));
  [%expect {| Verified_sat.Unsat |}]

(* More complex edge case tests *)

let%expect_test "tautology clause should be ignored" =
  let clauses = clause_set_of_lists [ [ Pos 0; Neg 0 ]; [ Pos 1 ] ] in
  (let result = clauses |> dp in
   print_endline (show_sresult result));
  [%expect {| Verified_sat.Sat |}]

let%expect_test "multiple unit clauses in sequence" =
  let clauses =
    clause_set_of_lists
      [ [ Pos 0 ]; [ Pos 1 ]; [ Pos 2 ]; [ Neg 0; Neg 1; Neg 2; Pos 3 ] ]
  in
  (let result = clauses |> dp in
   print_endline (show_sresult result));
  [%expect {| Verified_sat.Sat |}]

let%expect_test "resolution creates tautology" =
  let clauses =
    clause_set_of_lists
      [ [ Pos 0; Pos 1 ]; [ Neg 0; Neg 1 ]; [ Pos 0; Neg 1 ]; [ Neg 0; Pos 1 ] ]
  in
  (let result = clauses |> dp in
   print_endline (show_sresult result));
  [%expect {| Verified_sat.Unsat |}]

let%expect_test "pure literal with multiple occurrences" =
  let clauses =
    clause_set_of_lists
      [
        [ Pos 0; Pos 1 ];
        [ Pos 0; Pos 2 ];
        [ Pos 0; Pos 3 ];
        [ Neg 1; Neg 2; Neg 3 ];
      ]
  in
  (let result = clauses |> dp in
   print_endline (show_sresult result));
  [%expect {| Verified_sat.Sat |}]

let%expect_test "mixed unit propagation and pure literal elimination" =
  let clauses =
    clause_set_of_lists
      [ [ Pos 0 ]; [ Neg 0; Pos 1; Pos 2 ]; [ Pos 3 ]; [ Neg 3; Pos 4 ] ]
  in
  (let result = clauses |> dp in
   print_endline (show_sresult result));
  [%expect {| Verified_sat.Sat |}]

let%expect_test "horn clause satisfiable" =
  (* Classic Horn clause: (¬0 ∨ ¬1 ∨ 2) ∧ (0) ∧ (1) - should derive 2 *)
  let clauses =
    clause_set_of_lists [ [ Neg 0; Neg 1; Pos 2 ]; [ Pos 0 ]; [ Pos 1 ] ]
  in
  (let result = clauses |> dp in
   print_endline (show_sresult result));
  [%expect {| Verified_sat.Sat |}]

let%expect_test "horn clause unsatisfiable" =
  (* (¬0 ∨ ¬1) ∧ (0) ∧ (1) - should be UNSAT *)
  let clauses =
    clause_set_of_lists [ [ Neg 0; Neg 1 ]; [ Pos 0 ]; [ Pos 1 ] ]
  in
  (let result = clauses |> dp in
   print_endline (show_sresult result));
  [%expect {| Verified_sat.Unsat |}]

let%expect_test "resolution with longer clauses" =
  (* Test resolution doesn't lose literals *)
  let clauses =
    clause_set_of_lists
      [
        [ Pos 0; Pos 1; Pos 2 ];
        [ Neg 0; Pos 3; Pos 4 ];
        [ Neg 1; Neg 2; Neg 3; Neg 4 ];
      ]
  in
  (let result = clauses |> dp in
   print_endline (show_sresult result));
  [%expect {| Verified_sat.Sat |}]

let%expect_test "duplicate literals in clauses" =
  (* Should handle duplicate literals gracefully *)
  let clauses =
    clause_set_of_lists
      [ [ Pos 0; Pos 0; Pos 1 ]; [ Neg 0; Neg 0 ]; [ Neg 1; Pos 2; Pos 2 ] ]
  in
  (let result = clauses |> dp in
   print_endline (show_sresult result));
  [%expect {| Verified_sat.Sat |}]

let%expect_test "three variable satisfiable" =
  (* (0 ∨ 1 ∨ 2) ∧ (¬0 ∨ 1) ∧ (¬1 ∨ 2) ∧ (¬2) - should be UNSAT *)
  let clauses =
    clause_set_of_lists
      [ [ Pos 0; Pos 1; Pos 2 ]; [ Neg 0; Pos 1 ]; [ Neg 1; Pos 2 ]; [ Neg 2 ] ]
  in
  (let result = clauses |> dp in
   print_endline (show_sresult result));
  [%expect {| Verified_sat.Unsat |}]

let%expect_test "pigeonhole principle 2 pigeons 1 hole" =
  (* 2 pigeons, 1 hole - should be UNSAT *)
  (* 0 ∨ 1 (at least one pigeon in hole) ∧ ¬0 ∨ ¬1 (at most one pigeon in hole) ∧ 0 ∧ 1 (both pigeons must be placed) *)
  let clauses =
    clause_set_of_lists
      [ [ Pos 0; Pos 1 ]; [ Neg 0; Neg 1 ]; [ Pos 0 ]; [ Pos 1 ] ]
  in
  (let result = clauses |> dp in
   print_endline (show_sresult result));
  [%expect {| Verified_sat.Unsat |}]

(* Tests moved from main.ml *)

let%expect_test "basic unsat formula" =
  let rawU = [ [ Pos 0; Pos 1 ]; [ Neg 0; Pos 1 ]; [ Neg 1 ] ] in
  (let result = rawU |> formula_of_list |> dp in
   print_endline (show_sresult result));
  [%expect {| Verified_sat.Unsat |}]

let%expect_test "basic sat formula" =
  let rawS = [ [ Pos 0; Pos 1 ]; [ Neg 0; Pos 2 ]; [ Neg 1; Pos 2 ] ] in
  (let result = rawS |> formula_of_list |> dp in
   print_endline (show_sresult result));
  [%expect {| Verified_sat.Sat |}]

let%expect_test "empty formula is satisfiable" =
  let empty = [] in
  (let result = empty |> formula_of_list |> dp in
   print_endline (show_sresult result));
  [%expect {| Verified_sat.Sat |}]

let%expect_test "formula with empty clause is unsatisfiable" =
  let empty_clause = [ [] ] in
  (let result = empty_clause |> formula_of_list |> dp in
   print_endline (show_sresult result));
  [%expect {| Verified_sat.Unsat |}]

let%expect_test "single unit clause is satisfiable" =
  let single_unit = [ [ Pos 0 ] ] in
  (let result = single_unit |> formula_of_list |> dp in
   print_endline (show_sresult result));
  [%expect {| Verified_sat.Sat |}]

let%expect_test "contradictory unit clauses are unsatisfiable" =
  let contradictory_units = [ [ Pos 0 ]; [ Neg 0 ] ] in
  (let result = contradictory_units |> formula_of_list |> dp in
   print_endline (show_sresult result));
  [%expect {| Verified_sat.Unsat |}]

let%expect_test "pure literal formula is satisfiable" =
  let pure_literal = [ [ Pos 0; Pos 1 ]; [ Pos 0; Pos 2 ] ] in
  (let result = pure_literal |> formula_of_list |> dp in
   print_endline (show_sresult result));
  [%expect {| Verified_sat.Sat |}]

let%expect_test "tautology formula is satisfiable" =
  let tautology = [ [ Pos 0; Neg 0 ] ] in
  (let result = tautology |> formula_of_list |> dp in
   print_endline (show_sresult result));
  [%expect {| Verified_sat.Sat |}]

let%expect_test "unit propagation cascade is unsatisfiable" =
  let unit_prop_cascade =
    [ [ Pos 0 ]; [ Neg 0; Pos 1 ]; [ Neg 1; Pos 2 ]; [ Neg 2 ] ]
  in
  (let result = unit_prop_cascade |> formula_of_list |> dp in
   print_endline (show_sresult result));
  [%expect {| Verified_sat.Unsat |}]

let%expect_test "large satisfiable formula" =
  let large_sat =
    [
      [ Pos 0; Pos 1; Pos 2 ];
      [ Neg 0; Pos 3 ];
      [ Neg 1; Pos 4 ];
      [ Neg 2; Pos 5 ];
      [ Pos 6; Pos 7 ];
      [ Neg 6; Pos 8 ];
      [ Neg 7; Pos 9 ];
      [ Pos 10 ];
      [ Neg 3; Neg 4; Pos 11 ];
      [ Neg 5; Pos 12 ];
      [ Neg 8; Neg 9; Pos 13 ];
      [ Neg 11; Neg 12; Neg 13; Pos 14 ];
      [ Neg 14; Pos 15 ];
    ]
  in
  (let result = large_sat |> formula_of_list |> dp in
   print_endline (show_sresult result));
  [%expect {| Verified_sat.Sat |}]

let%expect_test "large unsatisfiable formula - pigeonhole 4 pigeons 3 holes" =
  let large_unsat =
    [
      [ Pos 0; Pos 1; Pos 2 ];
      [ Pos 3; Pos 4; Pos 5 ];
      [ Pos 6; Pos 7; Pos 8 ];
      [ Pos 9; Pos 10; Pos 11 ];
      [ Neg 0; Neg 3 ];
      [ Neg 0; Neg 6 ];
      [ Neg 0; Neg 9 ];
      [ Neg 1; Neg 4 ];
      [ Neg 1; Neg 7 ];
      [ Neg 1; Neg 10 ];
      [ Neg 2; Neg 5 ];
      [ Neg 2; Neg 8 ];
      [ Neg 2; Neg 11 ];
      [ Neg 3; Neg 6 ];
      [ Neg 3; Neg 9 ];
      [ Neg 4; Neg 7 ];
      [ Neg 4; Neg 10 ];
      [ Neg 5; Neg 8 ];
      [ Neg 5; Neg 11 ];
      [ Neg 6; Neg 9 ];
      [ Neg 7; Neg 10 ];
      [ Neg 8; Neg 11 ];
    ]
  in
  (let result = large_unsat |> formula_of_list |> dp in
   print_endline (show_sresult result));
  [%expect {| Verified_sat.Unsat |}]
