(** Primitive backward proof rules for propositional sequents.

    A rule inspects one goal sequent and either fails to apply or returns the
    subgoals that remain after applying the rule.

    These are primitive propositional proof steps. They do not manipulate full
    proof states directly; they only transform one sequent at a time. *)

(** The result of trying to apply a rule.

    - [None] means the rule does not apply.
    - [Some []] means the goal is solved.
    - [Some [g]] means one subgoal remains.
    - [Some [g1; g2]] means both subgoals remain to be proved. *)
type result = Sequent.t list option

(** Close a sequent when some formula appears on both the left and right sides. *)
val basic : Sequent.t -> result

(** Apply the left conjunction rule.

    [(P /\ Q), Gamma |- Delta] becomes [P, Q, Gamma |- Delta]. *)
val conj_left : Sequent.t -> result

(** Apply the right conjunction rule.

    [Gamma |- Delta, (P /\ Q)] becomes two subgoals:
    [Gamma |- Delta, P] and [Gamma |- Delta, Q]. *)
val conj_right : Sequent.t -> result

(** Apply the left disjunction rule.

    [(P \/ Q), Gamma |- Delta] becomes two subgoals:
    [P, Gamma |- Delta] and [Q, Gamma |- Delta]. *)
val disj_left : Sequent.t -> result

(** Apply the right disjunction rule.

    [Gamma |- Delta, (P \/ Q)] becomes one subgoal:
    [Gamma |- Delta, P, Q]. *)
val disj_right : Sequent.t -> result

(** Apply the left negation rule.

    [~P, Gamma |- Delta] becomes one subgoal:
    [Gamma |- Delta, P]. *)
val neg_left : Sequent.t -> result

(** Apply the right negation rule.

    [Gamma |- Delta, ~P] becomes one subgoal:
    [P, Gamma |- Delta]. *)
val neg_right : Sequent.t -> result

(** Apply the left implication rule.

    [(P --> Q), Gamma |- Delta] becomes two subgoals:
    [Gamma |- Delta, P] and [Q, Gamma |- Delta]. *)
val imp_left : Sequent.t -> result

(** Apply the right implication rule.

    [Gamma |- Delta, (P --> Q)] becomes one subgoal:
    [P, Gamma |- Delta, Q]. *)
val imp_right : Sequent.t -> result

(** Apply the left biconditional rule.

    [(P <-> Q), Gamma |- Delta] becomes one subgoal:
    [(P --> Q), (Q --> P), Gamma |- Delta]. *)
val iff_left : Sequent.t -> result

(** Apply the right biconditional rule.

    [Gamma |- Delta, (P <-> Q)] becomes two subgoals:
    [Gamma |- (P --> Q), Delta] and [Gamma |- (Q --> P), Delta]. *)
val iff_right : Sequent.t -> result
