open Verified_sat
let () = print_endline "Hello, World!"


let rawU = [[Pos 0; Pos 1]; [Neg 0; Pos 1]; [Neg 1]] (* Unsat *)
let () = rawU |> formula_of_list |> dp |> show_sresult |> print_endline

let rawS = [[Pos 0; Pos 1]; [Neg 0; Pos 2]; [Neg 1; Pos 2]] (* Sat *)
let () = rawS |> formula_of_list |> dp |> show_sresult |> print_endline

let empty = [] (* Sat - empty formula is trivially satisfiable *)
let () = empty |> formula_of_list |> dp |> show_sresult |> print_endline

let empty_clause = [[]] (* Unsat - contains empty clause *)
let () = empty_clause |> formula_of_list |> dp |> show_sresult |> print_endline
let single_unit = [[Pos 0]] (* Sat - single unit clause *)
let () = single_unit |> formula_of_list |> dp |> show_sresult |> print_endline

let contradictory_units = [[Pos 0]; [Neg 0]] (* Unsat - contradictory unit clauses *)
let () = contradictory_units |> formula_of_list |> dp |> show_sresult |> print_endline

let pure_literal = [[Pos 0; Pos 1]; [Pos 0; Pos 2]] (* Sat - Pos 0 is pure *)
let () = pure_literal |> formula_of_list |> dp |> show_sresult |> print_endline

let tautology = [[Pos 0; Neg 0]] (* Sat - tautology clause removed *)
let () = tautology |> formula_of_list |> dp |> show_sresult |> print_endline

let unit_prop_cascade = [[Pos 0]; [Neg 0; Pos 1]; [Neg 1; Pos 2]; [Neg 2]] (* Unsat - unit propagation cascade *)

let () = unit_prop_cascade |> formula_of_list |> dp |> show_sresult |> print_endline

let large_sat = [ (* Sat - larger satisfiable formula with mixed techniques *)
  [Pos 0; Pos 1; Pos 2]; [Neg 0; Pos 3]; [Neg 1; Pos 4]; [Neg 2; Pos 5];
  [Pos 6; Pos 7]; [Neg 6; Pos 8]; [Neg 7; Pos 9]; [Pos 10]; 
  [Neg 3; Neg 4; Pos 11]; [Neg 5; Pos 12]; [Neg 8; Neg 9; Pos 13];
  [Neg 11; Neg 12; Neg 13; Pos 14]; [Neg 14; Pos 15]
]
let () = large_sat |> formula_of_list |> dp |> show_sresult |> print_endline

let large_unsat = [ (* Unsat - pigeonhole principle: 4 pigeons, 3 holes *)
  [Pos 0; Pos 1; Pos 2]; [Pos 3; Pos 4; Pos 5]; [Pos 6; Pos 7; Pos 8]; [Pos 9; Pos 10; Pos 11];
  [Neg 0; Neg 3]; [Neg 0; Neg 6]; [Neg 0; Neg 9];
  [Neg 1; Neg 4]; [Neg 1; Neg 7]; [Neg 1; Neg 10];
  [Neg 2; Neg 5]; [Neg 2; Neg 8]; [Neg 2; Neg 11];
  [Neg 3; Neg 6]; [Neg 3; Neg 9]; [Neg 4; Neg 7]; [Neg 4; Neg 10];
  [Neg 5; Neg 8]; [Neg 5; Neg 11]; [Neg 6; Neg 9]; [Neg 7; Neg 10]; [Neg 8; Neg 11]
]
let () = large_unsat |> formula_of_list |> dp |> show_sresult |> print_endline


