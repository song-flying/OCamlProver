# Prover

A learning project for building a small tactical theorem prover in OCaml.

The project is being built in layers: propositional syntax, sequents,
primitive rules, proof states, tactics, tacticals, and eventually first-order
logic with unification.

## Current Scope

- Propositional formulas and sequents
- Handwritten parser for propositional formulas and sequents
- Backward sequent-calculus rules
- Proof states with open subgoals
- Tactics and tacticals for composing proof steps
- Unit and integration tests using Dune

## Run

```sh
dune exec prover
```

## Test

```sh
dune test
```
