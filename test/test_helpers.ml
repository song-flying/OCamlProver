module Sequent = Prover.Sequent

let expect_equal ~expected ~actual =
  if actual <> expected then
    failwith
      (Printf.sprintf "expected: %S\nbut got:  %S" expected actual)

let expect_raises f =
  try
    let _ = f () in
    failwith "expected exception, but computation succeeded"
  with
  | Failure _ -> ()

let string_of_rule_result = function
  | None -> "None"
  | Some sequents ->
    sequents
    |> List.map Sequent.string_of_sequent
    |> String.concat "; "
    |> Printf.sprintf "Some [%s]"

let string_of_goals goals =
  goals
  |> List.map Sequent.string_of_sequent
  |> String.concat "; "
  |> Printf.sprintf "[%s]"
