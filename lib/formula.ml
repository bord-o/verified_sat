type literal = Pos of int | Neg of int [@@deriving show]
type sresult = Sat | Unsat [@@deriving show]
type lformula = literal list list [@@deriving show]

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

let list_of_formula f =
  ClauseSet.fold (fun c acc -> LiteralSet.to_list c :: acc) f []

type clause = LiteralSet.t
type formula = ClauseSet.t
type resolution_pairs = LiteralSet.t * LiteralSet.t

let opposite_lit = function Pos n -> Neg n | Neg n -> Pos n
