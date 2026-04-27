
type result = Sequent.t list option

(** Close a sequent when some formula appears on both the left and right sides. *)
let basic sqt = 
  let left, right = Sequent.left sqt, Sequent.right sqt in 
  let common = left |> List.filter (fun x -> List.mem x right) in 
  match common with
  | [] -> None
  | _ -> Some []

(** Replace the first formula accepted by [destruct] with all of its parts.

    This is useful for non-branching rules that expand one formula into several
    formulas on the same side of the sequent. *)
let rec separate formulas acc destruct = 
  match formulas with
  | [] -> None
  | hd::tl -> 
    match destruct hd with
    | Some parts -> 
      let heads = List.rev acc in 
      Some(heads @ (parts @ tl))
    | None -> 
      separate tl (hd::acc) destruct

(** Replace the first formula accepted by [destruct] once for each part.

    This is useful for branching rules: each returned formula list becomes a
    different subgoal. *)
let rec split formulas acc destruct = 
  match formulas with
  | [] -> None
  | hd :: tl -> 
    match destruct hd with
    | Some parts -> 
      let heads = List.rev acc in 
      Some (List.map (fun part -> heads @ (part :: tl)) parts)
    | _ -> 
      split tl (hd :: acc) destruct

(** Remove the first formula accepted by [destruct] and return its parts.

    This is useful when a rule moves the inside of a formula to the other side
    of the sequent, as in the negation rules. *)
let rec extract formulas acc destruct = 
  match formulas with
  | [] -> None
  | hd :: tl -> 
    match destruct hd with
    | Some parts -> 
      let heads = List.rev acc in 
      Some (parts, heads @ tl)
    | _ -> extract tl (hd::acc) destruct

(** Apply the left conjunction rule.

    [(P /\ Q), Gamma |- Delta] becomes [P, Q, Gamma |- Delta]. *)
let conj_left sqt = 
  let left, right = Sequent.left sqt, Sequent.right sqt in 
  let new_left = separate left [] (function
  | Syntax.And(p, q) -> Some [p; q]
  | _ -> None) in 
  new_left |> Option.map (fun left -> [Sequent.make left right])

(** Apply the right conjunction rule.

    [Gamma |- Delta, (P /\ Q)] becomes two subgoals:
    [Gamma |- Delta, P] and [Gamma |- Delta, Q]. *)
let conj_right sqt = 
  let left, right = Sequent.left sqt, Sequent.right sqt in
  let new_rights = split right [] (function
  | Syntax.And(p, q) -> Some [p; q]
  | _ -> None) in 
  new_rights |> Option.map (fun l -> l |> List.map (fun right -> Sequent.make left right))

(** Apply the left disjunction rule.

    [(P \/ Q), Gamma |- Delta] becomes two subgoals:
    [P, Gamma |- Delta] and [Q, Gamma |- Delta]. *)
let disj_left sqt = 
  let left, right = Sequent.left sqt, Sequent.right sqt in
  let new_lefts = split left [] (function
  | Syntax.Or(p, q) -> Some [p; q]
  | _ -> None) in 
  new_lefts |> Option.map (fun l -> l |> List.map (fun left -> Sequent.make left right))

(** Apply the right disjunction rule.

    [Gamma |- Delta, (P \/ Q)] becomes one subgoal:
    [Gamma |- Delta, P, Q]. *)
let disj_right sqt = 
  let left, right = Sequent.left sqt, Sequent.right sqt in 
  let new_right = separate right [] (function
  | Syntax.Or(p, q) -> Some [p; q]
  | _ -> None) in 
  new_right |> Option.map (fun right -> [Sequent.make left right])

(** Apply the left negation rule.

    [~P, Gamma |- Delta] becomes one subgoal:
    [Gamma |- Delta, P]. *)
let neg_left sqt = 
  let left, right = Sequent.left sqt, Sequent.right sqt in 
  let extracted = extract left [] (function
  | Syntax.Not p -> Some [p]
  | _ -> None) in 
  match extracted with
  | Some ([p], new_left) -> 
    let new_right = p :: right in 
    Some [Sequent.make new_left new_right]
  | _ -> None

(** Apply the right negation rule.

    [Gamma |- Delta, ~P] becomes one subgoal:
    [P, Gamma |- Delta]. *)
let neg_right sqt = 
  let left, right = Sequent.left sqt, Sequent.right sqt in 
  let extracted = extract right [] (function
  | Syntax.Not p -> Some [p]
  | _ -> None) in 
  match extracted with
  | Some ([p], new_right) -> 
    let new_left = p :: left in 
    Some [Sequent.make new_left new_right]
  | _ -> None

(** Apply the left implication rule.

  [(P --> Q), Gamma |- Delta] becomes two subgoals:
  [Gamma |- Delta, P] and [Q, Gamma |- Delta]. *)
let imp_left sqt = 
  let left, right = Sequent.left sqt, Sequent.right sqt in 
  let extracted = extract left [] (function
  | Syntax.Imp(p, q) -> Some [p; q]
  | _ -> None) in 
  match extracted with
  | Some ([p;q], new_left) -> 
    Some [
      Sequent.make new_left (p::right);
      Sequent.make (q::new_left) right
    ]
  | _ -> None

(** Apply the right implication rule.

    [Gamma |- Delta, (P --> Q)] becomes one subgoal:
    [P, Gamma |- Delta, Q]. *)
let imp_right sqt = 
  let left, right = Sequent.left sqt, Sequent.right sqt in 
  let extracted = extract right [] (function
  | Syntax.Imp(p, q) -> Some [p; q]
  | _ -> None) in 
  match extracted with
  | Some ([p;q], new_right) -> 
    Some [
      Sequent.make (p::left) (q::new_right)
    ]
  | _ -> None

(** Apply the left biconditional rule.

    [(P <-> Q), Gamma |- Delta] becomes one subgoal:
    [(P --> Q), (Q --> P), Gamma |- Delta]. *)
let iff_left sqt = 
  let left, right = Sequent.left sqt, Sequent.right sqt in 
  let extracted = extract left [] (function
  | Syntax.Iff(p, q) -> Some [p; q]
  | _ -> None) in 
  match extracted with
  | Some ([p;q], new_left) -> 
    Some [
      Sequent.make (Syntax.Imp(p,q)::Syntax.Imp(q,p)::new_left) right
    ]
  | _ -> None

(** Apply the right biconditional rule.

    [Gamma |- Delta, (P <-> Q)] becomes two subgoals:
    [Gamma |- (P --> Q), Delta] and [Gamma |- (Q --> P), Delta]. *)
let iff_right sqt = 
  let left, right = Sequent.left sqt, Sequent.right sqt in
  let extracted = extract right [] (function
  | Syntax.Iff(p, q) -> Some [p; q]
  | _ -> None) in 
  match extracted with
  | Some ([p;q], new_right) -> 
    Some [
      Sequent.make left (Syntax.Imp(p,q)::new_right);
      Sequent.make left (Syntax.Imp(q,p)::new_right)
    ]
  | _ -> None