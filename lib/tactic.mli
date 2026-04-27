(** Proof-state-level proof steps.

    A tactic transforms a proof state or fails. Primitive tactics are built by
    lifting sequent rules so they act on a selected open goal. Goal indexes in
    this module are one-based, matching the proof-state display. *)

(** A tactic consumes a proof state and either returns a refined proof state or
    fails with [None]. *)
type t = Proof_state.t -> Proof_state.t option

(** Lift a primitive sequent rule into a tactic on a one-based subgoal index.

    Index [1] selects the first open goal. Indexes less than [1], indexes beyond
    the current goal list, and rules that do not apply all fail with [None]. *)
val of_rule : int -> (Sequent.t -> Rule.result) -> t

(** Close the first open goal if it is immediately basic. *)
val basic : t

(** Close the selected goal if it is immediately basic. *)
val basic_at : int -> t

(** Apply the left conjunction rule to the first open goal. *)
val conj_left : t

(** Apply the left conjunction rule to the selected goal. *)
val conj_left_at : int -> t

(** Apply the right conjunction rule to the first open goal. *)
val conj_right : t

(** Apply the right conjunction rule to the selected goal. *)
val conj_right_at : int -> t

(** Apply the left disjunction rule to the first open goal. *)
val disj_left : t

(** Apply the left disjunction rule to the selected goal. *)
val disj_left_at : int -> t

(** Apply the right disjunction rule to the first open goal. *)
val disj_right : t

(** Apply the right disjunction rule to the selected goal. *)
val disj_right_at : int -> t

(** Apply the left negation rule to the first open goal. *)
val neg_left : t

(** Apply the left negation rule to the selected goal. *)
val neg_left_at : int -> t

(** Apply the right negation rule to the first open goal. *)
val neg_right : t

(** Apply the right negation rule to the selected goal. *)
val neg_right_at : int -> t

(** Apply the left implication rule to the first open goal. *)
val imp_left : t

(** Apply the left implication rule to the selected goal. *)
val imp_left_at : int -> t

(** Apply the right implication rule to the first open goal. *)
val imp_right : t

(** Apply the right implication rule to the selected goal. *)
val imp_right_at : int -> t

(** Apply the left biconditional rule to the first open goal. *)
val iff_left : t

(** Apply the left biconditional rule to the selected goal. *)
val iff_left_at : int -> t

(** Apply the right biconditional rule to the first open goal. *)
val iff_right : t

(** Apply the right biconditional rule to the selected goal. *)
val iff_right_at : int -> t
