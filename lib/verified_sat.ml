type literal = Pos of int | Neg of int [@@deriving show]
type sresult = Sat | Unsat [@@deriving show]
type lformula = literal list list  [@@deriving show]

let literalCompare l r =
  match (l, r) with
  | Pos n, Pos m -> compare n m
  | Neg n, Neg m ->
      compare m n
      (* This is backward because the coefficient is always positive but the direction should be flipped *)
  | Pos _, Neg _ -> 1
  | Neg _, Pos _ -> -1

module LiteralSet = Set.Make (struct
  type t = literal

  let compare = literalCompare
end)

module ClauseSet = Set.Make (struct
    type t = LiteralSet.t

  let compare = LiteralSet.compare
end)

module ClausePairSet = Set.Make (struct
  type t = LiteralSet.t * LiteralSet.t

  (* basic lexicographic ordering for pairs *)
  let compare (a, b) (a', b') =
    let a_comp = LiteralSet.compare a a' in
    let b_comp = LiteralSet.compare b b' in
    match (a_comp, b_comp) with 0, 0 -> 0 | -1, _ -> -1 | 0, -1 -> -1 | _ -> 1
end)

let formula_of_list f = ClauseSet.of_list (f |> List.map LiteralSet.of_list)
let list_of_formula f = ( ClauseSet.fold (fun c acc -> LiteralSet.to_list c :: acc ) f [])

type clause = LiteralSet.t
type formula = ClauseSet.t
type resolution_pairs = LiteralSet.t * LiteralSet.t

let () = print_endline @@ show_literal (Pos 0)
let opposite_lit = function Pos n -> Neg n | Neg n -> Pos n
let has_empty_clause = ClauseSet.mem LiteralSet.empty
let is_unit_clause c = LiteralSet.cardinal c = 1

let unit_literals (f : formula) : LiteralSet.t =
  ClauseSet.fold
    (fun clause acc -> LiteralSet.add (LiteralSet.choose clause) acc)
    (f |> ClauseSet.filter is_unit_clause)
    LiteralSet.empty

let all_literals f =
  ClauseSet.fold (fun c acc -> LiteralSet.union c acc) f LiteralSet.empty

let unit_prop_step f uc =
  if ClauseSet.cardinal f = 0 then f
  else
    let pos_filt =
      f |> ClauseSet.filter (fun c -> not @@ LiteralSet.mem uc c)
    in
    let neg_lit = opposite_lit uc in
    let neg_filt =
    pos_filt |> ClauseSet.filter (fun c -> LiteralSet.mem neg_lit c)
    in
    ClauseSet.union
      (ClauseSet.diff pos_filt neg_filt)
      (ClauseSet.map
         (fun c -> LiteralSet.diff c (LiteralSet.singleton neg_lit))
         neg_filt)

let unit_prop f =
  let lits = unit_literals f in
  if LiteralSet.cardinal lits = 0 then f
  else unit_prop_step f (LiteralSet.max_elt lits)

let has_unit_prop f = LiteralSet.cardinal (unit_literals f) <> 0

let pure_literals f =
  let all = all_literals f in
  all |> LiteralSet.filter (fun l -> not @@ LiteralSet.mem (opposite_lit l) all)

let has_literal_elim f = LiteralSet.cardinal (pure_literals f) <> 0

let literal_elim f =
  let pure = pure_literals f in
  f |> ClauseSet.filter (fun c -> LiteralSet.disjoint c pure)

let clause_has_non_normal c =
  c |> LiteralSet.exists (fun l -> LiteralSet.mem (opposite_lit l) c)

let has_non_normal f = f |> ClauseSet.exists clause_has_non_normal

let non_normal_elim f =
  f |> ClauseSet.filter (fun c -> not @@ clause_has_non_normal c)

let resolution_pairs f choice =
  let pos_clauses = f |> ClauseSet.filter (fun c -> LiteralSet.mem choice c) in
  let neg_clauses =
    f |> ClauseSet.filter (fun c -> LiteralSet.mem (opposite_lit choice) c)
  in
  let res_pairs =
    Seq.product
      (pos_clauses |> ClauseSet.to_seq)
      (neg_clauses |> ClauseSet.to_seq)
    |> ClausePairSet.of_seq
  in
  res_pairs

let resolve f =
  let all = all_literals f in
  let pure = pure_literals f in
  let choice = LiteralSet.min_elt (LiteralSet.diff all pure) in
  let op_choice = opposite_lit choice in
  let pairs = resolution_pairs f choice in
  let additions =
    ClausePairSet.fold
      (fun pair acc ->
        ClauseSet.add
          (LiteralSet.diff
             (LiteralSet.union (fst pair) (snd pair))
             (LiteralSet.empty |> LiteralSet.add choice
            |> LiteralSet.add op_choice))
          acc)
      pairs ClauseSet.empty
  in
  let sans_lit =
    f
    |> ClauseSet.filter @@ fun c ->
       not (LiteralSet.mem choice c || LiteralSet.mem op_choice c)
  in
  ClauseSet.union additions sans_lit

let rec dp f =
  (* print_endline @@ (f |> list_of_formula |> show_lformula); *)
  (* ignore @@ read_line (); *)
  if ClauseSet.cardinal f = 0 then Sat
  else if has_empty_clause f then Unsat
  else if has_non_normal f then dp (non_normal_elim f)
  else if has_unit_prop f then dp (unit_prop f)
  else if has_literal_elim f then dp (literal_elim f)
  else dp (resolve f)



  
