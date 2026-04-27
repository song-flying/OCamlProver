
(** Run the first tactic, then run the second tactic on the resulting state. *)
let andthen tac1 tac2 state = 
  match tac1 state with
  | None -> None
  | Some next_state -> tac2 next_state

(** Try the first tactic; if it fails, try the second tactic on the original
    state. *)
let orelse tac1 tac2 state = 
  match tac1 state with
  | None -> tac2 state
  | Some _ as next -> next

(** Try a tactic; if it fails, keep the original state unchanged. *)
let optional tac state = 
  match tac state with
  | None -> Some state
  | Some _ as next -> next

(** Repeatedly apply a tactic until it fails, returning the last successful
    state.

    This assumes the repeated tactic makes progress whenever it succeeds. *)
let repeat tac state = 
  let rec repeat_iter curr_state = 
    match tac curr_state with
    | None -> Some curr_state
    | Some next_state -> repeat_iter next_state
  in 
  repeat_iter state
