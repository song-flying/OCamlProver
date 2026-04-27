(** A proof state containing zero or more open goals. *)
type t = Sequent.t list

(** Create an initial proof state with one open goal. *)
let initial sqt = [sqt]

(** Return the currently open goals. *)
let goals state = state

(** Test whether there are no open goals left. *)
let is_solved state = state = []

(** Apply a rule to the first open goal.

    If the rule applies, the first goal is replaced by the returned subgoals.
    If there are no goals, or if the rule does not apply, return [None]. *)
let apply_first rule = function
  | [] -> None
  | hd :: tl -> 
    match rule hd with
    | None -> None
    | Some goals -> Some (goals @ tl)

(** Apply a rule to the open goal at the given zero-based index.

    If the rule applies, the selected goal is replaced by the returned subgoals.
    If the index is out of range, or if the rule does not apply, return [None]. *)
let rec apply_at index rule state = 
  if index < 0 then 
    None
  else 
    match state with 
    | [] -> None
    | hd :: tl -> 
      if index = 0 then 
        apply_first rule state
      else 
        apply_at (index-1) rule tl 
        |> Option.map (fun goals -> hd::goals)

let pp fmt state =
  state
  |> List.map Sequent.string_of_sequent
  |> String.concat " ; "
  |> Format.fprintf fmt "{%s}"

let string_of_state state = Format.asprintf "%a" pp state
