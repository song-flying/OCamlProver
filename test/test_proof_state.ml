open Prover.Syntax
open Test_helpers

module Parser = Prover.Parser
module Proof_state = Prover.Proof_state
module Rule = Prover.Rule
module Sequent = Prover.Sequent

let test_initial_proof_state_has_one_goal () =
  let goal = Sequent.make [Atom "P"] [Atom "Q"] in
  let state = Proof_state.initial goal in
  expect_equal ~expected:"[P |- Q]" ~actual:(string_of_goals (Proof_state.goals state))

let test_initial_proof_state_is_not_solved () =
  let goal = Sequent.make [Atom "P"] [Atom "Q"] in
  let state = Proof_state.initial goal in
  expect_equal ~expected:"false" ~actual:(string_of_bool (Proof_state.is_solved state))

let test_apply_first_can_close_first_goal () =
  let goal = Sequent.make [Atom "P"] [Atom "P"] in
  let state = Proof_state.initial goal in
  match Proof_state.apply_first Rule.basic state with
  | None -> failwith "expected Rule.basic to apply"
  | Some state ->
    expect_equal ~expected:"true" ~actual:(string_of_bool (Proof_state.is_solved state))

let test_apply_first_can_replace_first_goal_with_two_subgoals () =
  let goal = Sequent.make [Atom "P"] [And (Atom "Q", Atom "R")] in
  let state = Proof_state.initial goal in
  match Proof_state.apply_first Rule.conj_right state with
  | None -> failwith "expected Rule.conj_right to apply"
  | Some state ->
    expect_equal ~expected:"[P |- Q; P |- R]" ~actual:(string_of_goals (Proof_state.goals state))

let test_apply_first_fails_when_rule_does_not_apply () =
  let goal = Sequent.make [Atom "P"] [Atom "Q"] in
  let state = Proof_state.initial goal in
  match Proof_state.apply_first Rule.conj_right state with
  | None -> ()
  | Some _ -> failwith "expected Rule.conj_right not to apply"

let test_apply_at_can_apply_to_non_first_goal () =
  let goal = Sequent.make [Atom "P"] [And (Atom "Q", Atom "P")] in
  let state = Proof_state.initial goal in
  match Proof_state.apply_first Rule.conj_right state with
  | None -> failwith "expected Rule.conj_right to apply"
  | Some state ->
    match Proof_state.apply_at 1 Rule.basic state with
    | None -> failwith "expected Rule.basic to apply to second goal"
    | Some state ->
      expect_equal ~expected:"[P |- Q]" ~actual:(string_of_goals (Proof_state.goals state))

let test_apply_at_preserves_goals_around_selected_goal () =
  let goal = Sequent.make [Atom "P"] [And (Atom "P", Atom "R")] in
  let state = Proof_state.initial goal in
  match Proof_state.apply_first Rule.conj_right state with
  | None -> failwith "expected Rule.conj_right to apply"
  | Some state ->
    match Proof_state.apply_at 0 Rule.basic state with
    | None -> failwith "expected Rule.basic to apply to first goal"
    | Some state ->
      expect_equal ~expected:"[P |- R]" ~actual:(string_of_goals (Proof_state.goals state))

let test_apply_at_fails_for_out_of_range_index () =
  let goal = Sequent.make [Atom "P"] [Atom "P"] in
  let state = Proof_state.initial goal in
  match Proof_state.apply_at 1 Rule.basic state with
  | None -> ()
  | Some _ -> failwith "expected out-of-range index to fail"

let test_string_of_proof_state_with_multiple_goals () =
  let goal = Parser.parse_sequent "P |- Q /\\ R" in
  let state = Proof_state.initial goal in
  match Proof_state.apply_first Rule.conj_right state with
  | None -> failwith "expected Rule.conj_right to apply"
  | Some state ->
    expect_equal ~expected:"{P |- Q ; P |- R}" ~actual:(Proof_state.string_of_state state)

let () =
  test_initial_proof_state_has_one_goal ();
  test_initial_proof_state_is_not_solved ();
  test_apply_first_can_close_first_goal ();
  test_apply_first_can_replace_first_goal_with_two_subgoals ();
  test_apply_first_fails_when_rule_does_not_apply ();
  test_apply_at_can_apply_to_non_first_goal ();
  test_apply_at_preserves_goals_around_selected_goal ();
  test_apply_at_fails_for_out_of_range_index ();
  test_string_of_proof_state_with_multiple_goals ()
