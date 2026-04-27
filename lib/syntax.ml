
type formula = 
| Atom of string
| Not of formula
| And of formula * formula
| Or of formula * formula
| Imp of formula * formula
| Iff of formula * formula

let rec pp fmt = function
| Atom name -> Format.fprintf fmt "%s" name
| Not p -> Format.fprintf fmt "~%a" pp p
| And(p, q) -> Format.fprintf fmt "(%a /\\ %a)" pp p pp q
| Or(p, q) -> Format.fprintf fmt "(%a \\/ %a)" pp p pp q
| Imp(p, q) -> Format.fprintf fmt "(%a --> %a)" pp p pp q
| Iff(p, q) -> Format.fprintf fmt "(%a <-> %a)" pp p pp q

let string_of_formula formula = Format.asprintf "%a" pp formula

let string_of_formulas formulas = 
  formulas |> List.map string_of_formula |> String.concat ", "
