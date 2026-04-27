open Prover.Syntax
open Test_helpers

module Parser = Prover.Parser
module Sequent = Prover.Sequent

let test_string_of_formula () =
  let formula = And (Atom "P", Atom "Q") in
  expect_equal ~expected:"(P /\\ Q)" ~actual:(string_of_formula formula)

let test_string_of_negation () =
  let formula = Not (Atom "P") in
  expect_equal ~expected:"~P" ~actual:(string_of_formula formula)

let test_string_of_sequent () =
  let left = [Atom "P"; Atom "Q"] in
  let right = [Atom "R"] in
  let sequent = Sequent.make left right in
  expect_equal ~expected:"P, Q |- R" ~actual:(Sequent.string_of_sequent sequent)

let test_parse_atom_formula () =
  expect_equal ~expected:"P" ~actual:(string_of_formula (Parser.parse_formula "P"))

let test_parse_negated_formula () =
  expect_equal ~expected:"~P" ~actual:(string_of_formula (Parser.parse_formula "~P"))

let test_parse_formula_with_precedence () =
  expect_equal
    ~expected:"(P \\/ (Q /\\ R))"
    ~actual:(string_of_formula (Parser.parse_formula "P \\/ Q /\\ R"))

let test_parse_parenthesized_formula () =
  expect_equal
    ~expected:"((P /\\ Q) --> R)"
    ~actual:(string_of_formula (Parser.parse_formula "(P /\\ Q) --> R"))

let test_parse_implication_is_right_associative () =
  expect_equal
    ~expected:"(P --> (Q --> R))"
    ~actual:(string_of_formula (Parser.parse_formula "P --> Q --> R"))

let test_parse_simple_sequent () =
  expect_equal
    ~expected:"P, (P --> Q) |- Q"
    ~actual:(Sequent.string_of_sequent (Parser.parse_sequent "P, P --> Q |- Q"))

let test_parse_sequent_with_empty_left_side () =
  expect_equal
    ~expected:" |- (P \\/ ~P)"
    ~actual:(Sequent.string_of_sequent (Parser.parse_sequent "|- P \\/ ~P"))

let test_parse_conjunction_commutativity_goal () =
  expect_equal
    ~expected:"(P /\\ Q) |- (Q /\\ P)"
    ~actual:(Sequent.string_of_sequent (Parser.parse_sequent "P /\\ Q |- Q /\\ P"))

let test_parse_formula_raises_on_invalid_input () =
  expect_raises (fun () -> Parser.parse_formula "P /\\")

let test_parse_sequent_raises_on_invalid_input () =
  expect_raises (fun () -> Parser.parse_sequent "P, |- Q")

let () =
  test_string_of_formula ();
  test_string_of_negation ();
  test_string_of_sequent ();
  test_parse_atom_formula ();
  test_parse_negated_formula ();
  test_parse_formula_with_precedence ();
  test_parse_parenthesized_formula ();
  test_parse_implication_is_right_associative ();
  test_parse_simple_sequent ();
  test_parse_sequent_with_empty_left_side ();
  test_parse_conjunction_commutativity_goal ();
  test_parse_formula_raises_on_invalid_input ();
  test_parse_sequent_raises_on_invalid_input ()
