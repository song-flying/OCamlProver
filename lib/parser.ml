
type token = 
| ATOM of char
| NOT
| AND
| OR
| IMP
| IFF
| LPAREN
| RPAREN

type ('a, 'b) parsed = {
  value: 'a;
  remaining: 'b list
}

let empty v tokens = Ok {
  value = v;
  remaining = tokens
}

let pmap f p tokens = 
  match p tokens with
  | Ok {value=v; remaining=r} -> Ok {value=f v; remaining=r}
  | Error _ as e -> e

let ( >>> ) p1 p2 tokens = 
  match p1 tokens with
  | Ok {value=v1; remaining=r1} -> 
    begin 
      match p2 r1 with
      | Ok {value=v2; remaining=r2} -> Ok {value = (v1, v2); remaining = r2}
      | Error _ as e -> e
    end
  | Error _ as e -> e

let ( >>* ) p1 p2 = (p1 >>> p2) |> pmap (fun (_r1, r2) -> r2)

let ( *>> ) p1 p2 = (p1 >>> p2) |> pmap (fun (r1, _r2) -> r1)

let ( <|> ) p1 p2 tokens = 
    match p1 tokens with
    | Ok _ as result -> result
    | _ -> p2 tokens

let rec many p tokens = 
  match p tokens with
  | Ok {value=v; remaining=r1} -> 
    begin match many p r1 with
    | Ok {value=vs; remaining=r2} -> 
      Ok {value=v::vs; remaining=r2}
    | _ -> failwith "unexpected case"
    end
  | Error _ -> empty [] tokens

let token test = function
| [] -> Error "input is empty"
| hd :: tl -> 
  match test hd with
  | Some v -> Ok {value = v; remaining = tl}
  | None -> Error "match failed"

let token_atom = token (fun c -> 
  match c with
  | 'A'..'Z' -> Some (ATOM c)
  | 'a'..'z' -> Some (ATOM c)
  | _ -> None)

let token_space = token (fun c -> 
  match c with
  | ' ' | '\t' | '\n' -> Some ()
  | _ -> None)

let char c = token (fun c' -> if c = c' then Some c else None)

let rec chars c_list tokens = 
  match c_list with
  | [] -> Ok {value=[]; remaining=tokens}
  | c::cs -> 
    match char c tokens with
    | Error _ as e -> e
    | Ok {value=v; remaining=r1} -> 
      begin
        match chars cs r1 with
        | Error _ as e -> e
        | Ok {value=vs; remaining=r2} -> Ok {value=v::vs; remaining=r2}
      end

let explode s = (s |> String.to_seq |> List.of_seq)

let implode c_list = c_list |> List.to_seq |> String.of_seq

let str s tokens = chars (explode s) tokens
  |> Result.map (fun {value=c_list; remaining=r} -> {
    value = implode c_list;
    remaining = r
  })

let token_op op cons tokens = 
  tokens |> str op |> Result.map (fun r -> { r with value = cons})

let token_not = token_op "~" NOT
let token_and = token_op "/\\" AND
let token_or = token_op "\\/" OR
let token_imp = token_op "-->" IMP
let token_iff = token_op "<->" IFF
let token_lparen = token_op "(" LPAREN
let token_rparen = token_op ")" RPAREN

let identifier = token_atom
let operator = token_not <|> token_and <|> token_or <|> token_imp <|> token_iff
let paren = token_lparen <|> token_rparen
let spaces = many token_space

let unwrap = function
| Ok {value=v; remaining=[]} -> v
| _ -> failwith "lex failure"

let lex tokens = 
  (spaces >>* many (
    (identifier
    <|>
    operator
    <|>
    paren) *>> spaces)) tokens |> unwrap

let rec binary_op_left_assoc p_op p_right left_result = 
  match left_result with
  | Error _ as e -> e
  | Ok {value=left; remaining=r1} -> 
    match (p_op >>> p_right) r1 with
    | Error _ -> left_result
    | Ok {value=(op,right); remaining=r2} -> 
      binary_op_left_assoc p_op p_right (Ok {value=op left right; remaining=r2})

let rec binary_op_right_assoc p_left p_op tokens = 
  ((p_left >>> p_op >>> (binary_op_right_assoc p_left p_op))
  |> pmap (fun ((left, op), right) -> op left right)
  <|>
  p_left) tokens

let parse_op token cons tokens = 
  match tokens with
  | t::ts when t = token -> Ok {value=cons; remaining=ts}
  | _ -> Error "unexpected op"

let p_not = parse_op NOT (fun x -> Syntax.Not x)
let p_and = parse_op AND (fun x y -> Syntax.And(x,y))
let p_or = parse_op OR (fun x y -> Syntax.Or(x,y))
let p_imp = parse_op IMP (fun x y -> Syntax.Imp(x,y))
let p_iff = parse_op IFF (fun x y -> Syntax.Iff(x,y))
let p_lparen = parse_op LPAREN ()
let p_rparen = parse_op RPAREN ()

let p_id tokens = 
  match tokens with
  | (ATOM c)::ts -> Ok {value=Syntax.Atom (String.make 1 c); remaining=ts}
  | _ -> Error "not an atom"

let parse = 
  let rec expr_iff tokens = binary_op_right_assoc expr_imp p_iff tokens
  and expr_imp tokens = binary_op_right_assoc expr_or p_imp tokens
  and expr_or tokens = (expr_and tokens) |> binary_op_left_assoc p_or expr_and
  and expr_and tokens = (term tokens) |> binary_op_left_assoc p_and term
  and term tokens = 
    ((p_not >>> term) |> pmap (fun (_,formula) -> Syntax.Not formula)
    <|>
    p_id
    <|>
    (p_lparen >>* expr_iff *>> p_rparen)) tokens in 
  expr_iff

(** Parse a propositional formula from a string. *)
let parse_formula raw = 
  let tokens = lex (explode raw) in 
  parse tokens |> unwrap

let parse_formulas raw = 
  let split = Str.split (Str.regexp " *, *") raw in 
  split |> List.map parse_formula

let split_sequent raw =
  let n = String.length raw in
  let rec find i =
    if i + 1 >= n then
      None
    else if raw.[i] = '|' && raw.[i + 1] = '-' then
      Some i
    else
      find (i + 1)
  in
  match find 0 with
  | None -> failwith (Printf.sprintf "Missing turnstile in sequent: %s" raw)
  | Some i ->
    let left = String.sub raw 0 i |> String.trim in
    let right = String.sub raw (i + 2) (n - i - 2) |> String.trim in
    (left, right)

    (** Parse a sequent from a string. *)
let parse_sequent raw = 
  let raw_left, raw_right = split_sequent raw in
  let left =
    if raw_left = "" then
      []
    else
      parse_formulas raw_left
  in
  let right =
    if raw_right = "" then
      []
    else
      parse_formulas raw_right
  in
  Sequent.make left right
