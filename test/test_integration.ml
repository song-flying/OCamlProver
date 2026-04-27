open Prover.Syntax
open Test_helpers

module Parser = Prover.Parser
module Proof_state = Prover.Proof_state
module Rule = Prover.Rule
module Sequent = Prover.Sequent
module Tactic = Prover.Tactic
module Tactical = Prover.Tactical

let test_manual_proof_of_conjunction_commutativity () =
  let p = Atom "P" in
  let q = Atom "Q" in
  let goal = Sequent.make [And (p, q)] [And (q, p)] in
  let ( >>= ) = Option.bind in
  let result =
    Some (Proof_state.initial goal)
    >>= Proof_state.apply_first Rule.conj_right
    >>= Proof_state.apply_first Rule.conj_left
    >>= Proof_state.apply_first Rule.basic
    >>= Proof_state.apply_first Rule.conj_left
    >>= Proof_state.apply_first Rule.basic
  in
  match result with
  | None -> failwith "expected proof to complete"
  | Some state ->
    expect_equal ~expected:"true" ~actual:(string_of_bool (Proof_state.is_solved state))

let test_parsed_proof_of_conjunction_commutativity () =
  let goal = Parser.parse_sequent "P /\\ Q |- Q /\\ P" in
  let ( >>= ) = Option.bind in
  let result =
    Some (Proof_state.initial goal)
    >>= Proof_state.apply_first Rule.conj_right
    >>= Proof_state.apply_first Rule.conj_left
    >>= Proof_state.apply_first Rule.basic
    >>= Proof_state.apply_first Rule.conj_left
    >>= Proof_state.apply_first Rule.basic
  in
  match result with
  | None -> failwith "expected parsed proof to complete"
  | Some state ->
    expect_equal ~expected:"true" ~actual:(string_of_bool (Proof_state.is_solved state))

let test_end_to_end_parsed_tactical_proof () =
  let goal = Parser.parse_sequent "P /\\ Q |- Q /\\ P" in
  let initial_state = Proof_state.initial goal in
  expect_equal
    ~expected:"{(P /\\ Q) |- (Q /\\ P)}"
    ~actual:(Proof_state.string_of_state initial_state);
  let proof =
    Tactical.andthen Tactic.conj_right
      (Tactical.andthen
         (Tactical.andthen Tactic.conj_left Tactic.basic)
         (Tactical.andthen Tactic.conj_left Tactic.basic))
  in
  match proof initial_state with
  | None -> failwith "expected end-to-end proof to complete"
  | Some final_state ->
    expect_equal ~expected:"{}" ~actual:(Proof_state.string_of_state final_state);
    expect_equal ~expected:"true" ~actual:(string_of_bool (Proof_state.is_solved final_state))

let () =
  test_manual_proof_of_conjunction_commutativity ();
  test_parsed_proof_of_conjunction_commutativity ();
  test_end_to_end_parsed_tactical_proof ()
