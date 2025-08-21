theory ManualTests 
  imports Main Dp
begin


value "has_empty_clause { {Pos 2}, {Pos 1}} = False"

value "unit_literals {{Pos 1, Pos 2}, {Pos 3}}"

value "unit_prop_step {{Pos 2, Neg 1}, {Pos 1}} (Pos 1)"

value "unit_prop (unit_prop {{Pos 1, Pos 3, Neg 4}, {Pos 1, Neg 2, Neg 3, Pos 4}})"

value "all_literals  (unit_prop {{Pos 1, Pos 3, Neg 4}, {Pos 1, Neg 2, Neg 3, Pos 4}})"

value "pure_literals  (unit_prop {{Pos 1, Pos 3, Neg 4}, {Pos 1, Neg 2, Neg 3, Pos 4}})"

value "literal_elim   {{Pos 1, Pos 3, Neg 4}, {Pos 1, Neg 2, Neg 3, Pos 4}, {Neg 2, Pos 5}, {Neg 1}}"

value "clause_has_non_normal {Pos 1, Neg 1}"

value "non_normal_elim {{Pos 0, Pos 1, Neg 0}, {Pos 4}, {Pos 2, Neg 2}, {Neg 3}}"

value "resolution_pairs 
  {{Pos 1, Pos 2},
  {Pos 1, Neg 3, Pos 4},   
  {Neg 1, Pos 3},          
  {Neg 1, Neg 2, Neg 4}, 
  {Pos 2, Pos 3},          
  {Neg 5}} (Pos 1)"
  
value "resolve 
  {{Pos 1, Pos 2},
  {Pos 1, Neg 3, Pos 4},   
  {Neg 1, Pos 3},          
  {Neg 1, Neg 2, Neg 4}, 
  {Pos 2, Pos 3},          
  {Neg 5}}"
  
value "dp {{Pos 0, Pos 1}, {Neg 0, Pos 1}, {Neg 1}}"

value "dp {{Pos 0, Pos 1}, {Neg 0, Pos 2}, {Neg 1, Pos 2}}"




end
