open Test_helpers

module Parser = Prover.Parser
module Proof_state = Prover.Proof_state
module Tactic = Prover.Tactic
module Tactical = Prover.Tactical

let test_tactic_basic_closes_basic_goal () =
  let goal = Parser.parse_sequent "P |- P" in
  let state = Proof_state.initial goal in
  match Tactic.basic state with
  | None -> failwith "expected Tactic.basic to apply"
  | Some state ->
    expect_equal ~expected:"true" ~actual:(string_of_bool (Proof_state.is_solved state))

let test_tactic_basic_fails_on_non_basic_goal () =
  let goal = Parser.parse_sequent "P |- Q" in
  let state = Proof_state.initial goal in
  match Tactic.basic state with
  | None -> ()
  | Some _ -> failwith "expected Tactic.basic not to apply"

let test_tactic_conj_right_splits_first_goal () =
  let goal = Parser.parse_sequent "P |- Q /\\ R" in
  let state = Proof_state.initial goal in
  match Tactic.conj_right state with
  | None -> failwith "expected Tactic.conj_right to apply"
  | Some state ->
    expect_equal ~expected:"{P |- Q ; P |- R}" ~actual:(Proof_state.string_of_state state)

let test_tactic_proof_of_conjunction_commutativity () =
  let goal = Parser.parse_sequent "P /\\ Q |- Q /\\ P" in
  let ( >>= ) = Option.bind in
  let result =
    Some (Proof_state.initial goal)
    >>= Tactic.conj_right
    >>= Tactic.conj_left
    >>= Tactic.basic
    >>= Tactic.conj_left
    >>= Tactic.basic
  in
  match result with
  | None -> failwith "expected tactic proof to complete"
  | Some state ->
    expect_equal ~expected:"true" ~actual:(string_of_bool (Proof_state.is_solved state))

let test_tactical_andthen_sequences_two_tactics () =
  let goal = Parser.parse_sequent "P /\\ Q |- Q" in
  let state = Proof_state.initial goal in
  let tactic = Tactical.andthen Tactic.conj_left Tactic.basic in
  match tactic state with
  | None -> failwith "expected composed tactic to complete"
  | Some state ->
    expect_equal ~expected:"true" ~actual:(string_of_bool (Proof_state.is_solved state))

let test_tactical_orelse_uses_fallback_when_first_fails () =
  let goal = Parser.parse_sequent "P /\\ Q |- Q" in
  let state = Proof_state.initial goal in
  let tactic = Tactical.orelse Tactic.basic Tactic.conj_left in
  match tactic state with
  | None -> failwith "expected fallback tactic to apply"
  | Some state ->
    expect_equal ~expected:"{P, Q |- Q}" ~actual:(Proof_state.string_of_state state)

let test_tactical_optional_succeeds_with_original_state_when_tactic_fails () =
  let goal = Parser.parse_sequent "P |- Q" in
  let state = Proof_state.initial goal in
  let tactic = Tactical.optional Tactic.basic in
  match tactic state with
  | None -> failwith "expected optional tactic to succeed"
  | Some state ->
    expect_equal ~expected:"{P |- Q}" ~actual:(Proof_state.string_of_state state)

let test_tactical_repeat_applies_until_failure () =
  let goal = Parser.parse_sequent "P /\\ Q /\\ R |- R" in
  let state = Proof_state.initial goal in
  let tactic = Tactical.repeat Tactic.conj_left in
  match tactic state with
  | None -> failwith "expected repeat tactic to succeed"
  | Some state ->
    expect_equal ~expected:"{P, Q, R |- R}" ~actual:(Proof_state.string_of_state state)

let test_tactical_proof_of_conjunction_commutativity () =
  let goal = Parser.parse_sequent "P /\\ Q |- Q /\\ P" in
  let state = Proof_state.initial goal in
  let tactic =
    Tactical.andthen Tactic.conj_right
      (Tactical.andthen
         (Tactical.andthen Tactic.conj_left Tactic.basic)
         (Tactical.andthen Tactic.conj_left Tactic.basic))
  in
  match tactic state with
  | None -> failwith "expected tactical proof to complete"
  | Some state ->
    expect_equal ~expected:"true" ~actual:(string_of_bool (Proof_state.is_solved state))

let () =
  test_tactic_basic_closes_basic_goal ();
  test_tactic_basic_fails_on_non_basic_goal ();
  test_tactic_conj_right_splits_first_goal ();
  test_tactic_proof_of_conjunction_commutativity ();
  test_tactical_andthen_sequences_two_tactics ();
  test_tactical_orelse_uses_fallback_when_first_fails ();
  test_tactical_optional_succeeds_with_original_state_when_tactic_fails ();
  test_tactical_repeat_applies_until_failure ();
  test_tactical_proof_of_conjunction_commutativity ()
