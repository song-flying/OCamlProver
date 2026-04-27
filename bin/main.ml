module Parser = Prover.Parser
module Proof_state = Prover.Proof_state
module Tactic = Prover.Tactic
module Tactical = Prover.Tactical

let goal = Parser.parse_sequent "P /\\ Q, Q --> R |- R /\\ P"

type named_tactic = {
  name : string;
  tactic : Tactic.t;
}

let log_initial state =
  Printf.printf "goal: %s\n" (Proof_state.string_of_state state)

let log_step state step_name =
  Printf.printf "after %s:\n  %s\n" step_name (Proof_state.string_of_state state)

let ( >>= ) = Option.bind

let run goal steps =
  let initial = Proof_state.initial goal in
  log_initial initial;
  List.fold_left
    (fun state_opt step ->
      state_opt >>= fun state ->
      match step.tactic state with
      | None -> None
      | Some next_state ->
        log_step next_state step.name;
        Some next_state)
    (Some initial)
    steps

let close_goal_by_left_conj i =
  Tactical.andthen (Tactic.conj_left_at i) (Tactic.basic_at i)

let proof_script =
  [
    {
      name = "conj_right_at 1";
      tactic = Tactic.conj_right_at 1;
    };
    {
      name = "conj_left_at 2 then basic_at 2";
      tactic = close_goal_by_left_conj 2;
    };
    {
      name = "conj_left_at 1";
      tactic = Tactic.conj_left_at 1;
    };
    {
      name = "imp_left_at 1";
      tactic = Tactic.imp_left_at 1;
    };
    {
      name = "repeat basic";
      tactic = Tactical.repeat Tactic.basic;
    };
  ]

let () =
  match run goal proof_script with
  | None -> failwith "proof failed"
  | Some state ->
    if Proof_state.is_solved state then
      print_endline "proof complete"
    else
      Printf.printf "remaining goals: %s\n" (Proof_state.string_of_state state)
