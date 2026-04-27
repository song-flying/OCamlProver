(** Propositional formulas for the first stage of the prover.

    This module only covers propositional logic. We will extend it later with
    terms, predicates, and quantifiers for first-order logic. *)

(** A propositional formula.

    [Atom "P"] represents an atomic proposition named ["P"].
    The other constructors correspond to the standard logical connectives. *)
type formula =
  | Atom of string
  | Not of formula
  | And of formula * formula
  | Or of formula * formula
  | Imp of formula * formula
  | Iff of formula * formula

(** Pretty-print a formula using OCaml's [Format] module.

    This is the main printer to use when composing output with other printers. *)
val pp : Format.formatter -> formula -> unit

(** Convert a formula to a printable string. *)
val string_of_formula : formula -> string

(** Convert a list of formulas to a printable string. *)
val string_of_formulas : formula list -> string
