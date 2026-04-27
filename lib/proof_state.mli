(** Proof states for manual backward proof refinement.

    A proof state records the open goals that still need to be proved. The
    representation is abstract so callers manipulate proof states through this
    module rather than depending on the internal list structure. *)

(** A proof state containing zero or more open goals. *)
type t

(** Create an initial proof state with one open goal. *)
val initial : Sequent.t -> t

(** Return the currently open goals in order. *)
val goals : t -> Sequent.t list

(** Test whether there are no open goals left. *)
val is_solved : t -> bool

(** Apply a rule to the first open goal.

    If the rule applies, the first goal is replaced by the returned subgoals.
    If there are no goals, or if the rule does not apply, return [None]. *)
val apply_first : (Sequent.t -> Rule.result) -> t -> t option

(** Apply a rule to the open goal at the given zero-based index.

    If the rule applies, the selected goal is replaced by the returned subgoals.
    If the index is out of range, or if the rule does not apply, return [None]. *)
val apply_at : int -> (Sequent.t -> Rule.result) -> t -> t option

(** Pretty-print a proof state using OCaml's [Format] module. *)
val pp : Format.formatter -> t -> unit

(** Convert a proof state to a printable string.

    This is a convenience wrapper around [pp]. *)
val string_of_state : t -> string
