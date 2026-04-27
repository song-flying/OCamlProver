module PS = Proof_state

type t = Proof_state.t -> Proof_state.t option

(** Lift a primitive sequent rule into a tactic on a one-based subgoal index. *)
let of_rule index rule = PS.apply_at (index-1) rule

(** Close the selected goal if it is immediately basic. *)
let basic_at i = of_rule i Rule.basic
let basic = basic_at 1

(** Apply the left conjunction rule to the selected goal. *)
let conj_left_at i = of_rule i Rule.conj_left
let conj_left = conj_left_at 1

(** Apply the right conjunction rule to the selected goal. *)
let conj_right_at i = of_rule i Rule.conj_right
let conj_right = conj_right_at 1

(** Apply the left disjunction rule to the selected goal. *)
let disj_left_at i = of_rule i Rule.disj_left
let disj_left = disj_left_at 1

(** Apply the right disjunction rule to the selected goal. *)
let disj_right_at i = of_rule i Rule.disj_right
let disj_right = disj_right_at 1

(** Apply the left negation rule to the selected goal. *)
let neg_left_at i = of_rule i Rule.neg_left
let neg_left = neg_left_at 1

(** Apply the right negation rule to the selected goal. *)
let neg_right_at i = of_rule i Rule.neg_right
let neg_right = neg_right_at 1

(** Apply the left implication rule to the selected goal. *)
let imp_left_at i = of_rule i Rule.imp_left
let imp_left = imp_left_at 1

(** Apply the right implication rule to the selected goal. *)
let imp_right_at i = of_rule i Rule.imp_right
let imp_right = imp_right_at 1

(** Apply the left biconditional rule to the selected goal. *)
let iff_left_at i = of_rule i Rule.iff_left
let iff_left = iff_left_at 1

(** Apply the right biconditional rule to the selected goal. *)
let iff_right_at i = of_rule i Rule.iff_right
let iff_right = iff_right_at 1
