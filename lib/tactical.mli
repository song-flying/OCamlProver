(** Combinators for building larger tactics from smaller tactics.

    A tactical does not inspect formulas or sequents directly. It only controls
    how existing tactics are applied to proof states. *)

(** Run the first tactic, then run the second tactic on the resulting state. *)
val andthen : Tactic.t -> Tactic.t -> Tactic.t

(** Try the first tactic; if it fails, try the second tactic on the original
    state. *)
val orelse : Tactic.t -> Tactic.t -> Tactic.t

(** Try a tactic; if it fails, keep the original state unchanged. *)
val optional : Tactic.t -> Tactic.t

(** Repeatedly apply a tactic until it fails, returning the last successful
    state.

    This assumes the repeated tactic makes progress whenever it succeeds. *)
val repeat : Tactic.t -> Tactic.t
