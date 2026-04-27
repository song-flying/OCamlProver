(** Parsing propositional formulas and sequents from strings.

    This module is intended as a small handwritten parser for the concrete
    syntax used in tests and examples.

    The current parser raises [Failure] on invalid input rather than returning
    a structured parse error. *)

(** Parse a propositional formula from a string.

    Accepted examples include:
    - [P]
    - [~P]
    - [P /\ Q]
    - [P --> Q]
    - [(P /\ Q) --> R]

    Raises [Failure] if the input cannot be parsed as a complete formula. *)
val parse_formula : string -> Syntax.formula

(** Parse a sequent from a string.

    Accepted examples include:
    - [P, P --> Q |- Q]
    - [|- P \/ ~P]
    - [P /\ Q |- Q /\ P]

    Empty left and right sides are allowed.

    Raises [Failure] if the input cannot be parsed as a complete sequent. *)
val parse_sequent : string -> Sequent.t
