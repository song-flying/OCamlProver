(** Sequents for backward proof.

    A sequent has a left side and a right side, usually written:

    {[
      phi_1, ..., phi_m |- psi_1, ..., psi_n
    ]}

    Intuitively, it means: if all formulas on the left hold, then at least one
    formula on the right must hold. *)

(** The type of sequents.

    The representation is kept abstract so the rest of the code depends on the
    interface rather than the concrete data layout. *)
type t

(** Build a sequent from its left and right sides. *)
val make : Syntax.formula list -> Syntax.formula list -> t

(** Return the formulas on the left side of the sequent.

    The current representation keeps formulas in list order. *)
val left : t -> Syntax.formula list

(** Return the formulas on the right side of the sequent.

    The current representation keeps formulas in list order. *)
val right : t -> Syntax.formula list

(** Pretty-print a sequent using OCaml's [Format] module. *)
val pp : Format.formatter -> t -> unit

(** Convert a sequent to a printable string.

    This is a convenience wrapper around [pp]. *)
val string_of_sequent : t -> string
