
type t = {
  left: Syntax.formula list;
  right: Syntax.formula list;
}

let make left right = {
  left = left;
  right = right;
}

let left sequent = sequent.left

let right sequent = sequent.right

let pp fmt sequent = 
  Format.fprintf fmt "%s |- %s" (Syntax.string_of_formulas (left sequent)) (Syntax.string_of_formulas (right sequent))

let string_of_sequent sequent = Format.asprintf "%a" pp sequent
