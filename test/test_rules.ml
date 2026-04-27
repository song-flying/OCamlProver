open Prover.Syntax
open Test_helpers

module Rule = Prover.Rule
module Sequent = Prover.Sequent

let test_basic_closes_shared_formula () =
  let sequent = Sequent.make [Atom "P"] [Atom "P"] in
  expect_equal ~expected:"Some []" ~actual:(string_of_rule_result (Rule.basic sequent))

let test_basic_fails_without_shared_formula () =
  let sequent = Sequent.make [Atom "P"] [Atom "Q"] in
  expect_equal ~expected:"None" ~actual:(string_of_rule_result (Rule.basic sequent))

let test_conj_left_breaks_one_left_conjunction () =
  let sequent = Sequent.make [And (Atom "P", Atom "Q")] [Atom "R"] in
  expect_equal
    ~expected:"Some [P, Q |- R]"
    ~actual:(string_of_rule_result (Rule.conj_left sequent))

let test_conj_right_breaks_one_right_conjunction () =
  let sequent = Sequent.make [Atom "P"] [And (Atom "Q", Atom "R")] in
  expect_equal
    ~expected:"Some [P |- Q; P |- R]"
    ~actual:(string_of_rule_result (Rule.conj_right sequent))

let test_disj_left_breaks_one_left_disjunction () =
  let sequent = Sequent.make [Or (Atom "P", Atom "Q")] [Atom "R"] in
  expect_equal
    ~expected:"Some [P |- R; Q |- R]"
    ~actual:(string_of_rule_result (Rule.disj_left sequent))

let test_disj_right_breaks_one_right_disjunction () =
  let sequent = Sequent.make [Atom "P"] [Or (Atom "Q", Atom "R")] in
  expect_equal
    ~expected:"Some [P |- Q, R]"
    ~actual:(string_of_rule_result (Rule.disj_right sequent))

let test_neg_left_moves_formula_to_right () =
  let sequent = Sequent.make [Not (Atom "P")] [Atom "Q"] in
  expect_equal
    ~expected:"Some [ |- P, Q]"
    ~actual:(string_of_rule_result (Rule.neg_left sequent))

let test_neg_right_moves_formula_to_left () =
  let sequent = Sequent.make [Atom "P"] [Not (Atom "Q")] in
  expect_equal
    ~expected:"Some [Q, P |- ]"
    ~actual:(string_of_rule_result (Rule.neg_right sequent))

let test_imp_left_breaks_one_left_implication () =
  let sequent = Sequent.make [Imp (Atom "P", Atom "Q"); Atom "A"] [Atom "R"] in
  expect_equal
    ~expected:"Some [A |- P, R; Q, A |- R]"
    ~actual:(string_of_rule_result (Rule.imp_left sequent))

let test_imp_right_breaks_one_right_implication () =
  let sequent = Sequent.make [Atom "A"] [Imp (Atom "P", Atom "Q"); Atom "R"] in
  expect_equal
    ~expected:"Some [P, A |- Q, R]"
    ~actual:(string_of_rule_result (Rule.imp_right sequent))

let test_iff_left_breaks_one_left_biconditional () =
  let sequent = Sequent.make [Iff (Atom "P", Atom "Q"); Atom "A"] [Atom "R"] in
  expect_equal
    ~expected:"Some [(P --> Q), (Q --> P), A |- R]"
    ~actual:(string_of_rule_result (Rule.iff_left sequent))

let test_iff_right_breaks_one_right_biconditional () =
  let sequent = Sequent.make [Atom "A"] [Iff (Atom "P", Atom "Q"); Atom "R"] in
  expect_equal
    ~expected:"Some [A |- (P --> Q), R; A |- (Q --> P), R]"
    ~actual:(string_of_rule_result (Rule.iff_right sequent))

let () =
  test_basic_closes_shared_formula ();
  test_basic_fails_without_shared_formula ();
  test_conj_left_breaks_one_left_conjunction ();
  test_conj_right_breaks_one_right_conjunction ();
  test_disj_left_breaks_one_left_disjunction ();
  test_disj_right_breaks_one_right_disjunction ();
  test_neg_left_moves_formula_to_right ();
  test_neg_right_moves_formula_to_left ();
  test_imp_left_breaks_one_left_implication ();
  test_imp_right_breaks_one_right_implication ();
  test_iff_left_breaks_one_left_biconditional ();
  test_iff_right_breaks_one_right_biconditional ()
