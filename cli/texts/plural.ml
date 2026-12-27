type op = Or | And | Eq | Ne | Lt | Le | Gt | Ge | Add | Sub | Mul | Div | Mod
type expr = N | Int of int | Not of expr | Op of op * expr * expr | If of expr * expr * expr
type t = { forms : int; expr : expr }

let one_or_many = { forms = 2; expr = Op (Ne, N, Int 1) }
let forms t = t.forms

(* C's own order: what binds least comes first *)
let levels = [ [ ("||", Or) ]; [ ("&&", And) ]; [ ("==", Eq); ("!=", Ne) ]; [ ("<=", Le); (">=", Ge); ("<", Lt); (">", Gt) ]; [ ("+", Add); ("-", Sub) ]; [ ("*", Mul); ("/", Div); ("%", Mod) ] ]

exception Wrong

let expression text =
  let text = String.concat "" (String.split_on_char ' ' text) in
  let at = ref 0 in
  let comes word = String.length text - !at >= String.length word && String.sub text !at (String.length word) = word in
  let take word = comes word && (at := !at + String.length word; true) in
  let want word = if not (take word) then raise Wrong in
  let rec choice () =
    let condition = binary levels in
    if take "?" then (
      let yes = choice () in
      want ":";
      If (condition, yes, choice ()))
    else condition
  and binary = function
    | [] -> single ()
    | ops :: tighter ->
      let rec more left =
        match List.find_opt (fun (word, _) -> take word) ops with Some (_, op) -> let right = binary tighter in more (Op (op, left, right)) | None -> left
      in
      more (binary tighter)
  and single () =
    if take "(" then (let inner = choice () in want ")"; inner)
    else if take "!" then Not (single ())
    else if take "n" then N
    else
      let from = !at in
      while !at < String.length text && match text.[!at] with '0' .. '9' -> true | _ -> false do incr at done;
      match int_of_string_opt (String.sub text from (!at - from)) with Some i -> Int i | None -> raise Wrong
  in
  let whole = choice () in
  if !at < String.length text then raise Wrong;
  whole

let truth b = if b then 1 else 0

(* where C would divide by nothing, it is nothing *)
let rec value n = function
  | N -> n
  | Int i -> i
  | Not e -> truth (value n e = 0)
  | If (c, yes, no) -> value n (if value n c <> 0 then yes else no)
  | Op (Or, a, b) -> truth (value n a <> 0 || value n b <> 0)
  | Op (And, a, b) -> truth (value n a <> 0 && value n b <> 0)
  | Op (op, a, b) -> (
    let a = value n a and b = value n b in
    match op with
    | Eq -> truth (a = b) | Ne -> truth (a <> b) | Lt -> truth (a < b) | Le -> truth (a <= b) | Gt -> truth (a > b) | Ge -> truth (a >= b)
    | Add -> a + b | Sub -> a - b | Mul -> a * b
    | Div -> if b = 0 then 0 else a / b
    | Mod -> if b = 0 then 0 else a mod b
    | Or | And -> assert false)

let form t n = value (abs n) t.expr

let parse text =
  let fields = List.map String.trim (String.split_on_char ';' text) in
  let field name = List.find_map (fun it -> let start = name ^ "=" in if String.starts_with ~prefix:start it then Some (String.sub it (String.length start) (String.length it - String.length start)) else None) fields in
  match (Option.bind (field "nplurals") int_of_string_opt, Option.map expression (field "plural")) with
  | Some forms, Some expr when forms > 0 -> (
    let t = { forms; expr } in
    match List.find_opt (fun n -> let f = form t n in f < 0 || f >= forms) (List.init 1000 Fun.id) with
    | None -> Ok t
    | Some n -> Error (Printf.sprintf "Plural-Forms gives %d the form %d, and there are %d, from 0 on" n (form t n) forms))
  | _ | (exception Wrong) -> Error "Plural-Forms is written like this: nplurals=2; plural=(n != 1);"

let word_of op = let same (_, one) = one = op in fst (List.find same (List.concat levels))

let rec js = function
  | N -> "n"
  | Int i -> string_of_int i
  | Not e -> "!" ^ js e
  | If (c, yes, no) -> Printf.sprintf "(%s?%s:%s)" (js c) (js yes) (js no)
  | Op (Div, a, b) -> Printf.sprintf "(%s/%s|0)" (js a) (js b)
  | Op (op, a, b) -> Printf.sprintf "(%s%s%s)" (js a) (word_of op) (js b)

let to_js t = Printf.sprintf "n=>+%s" (js t.expr)

let rec ocaml = function
  | N -> "n"
  | Int i -> string_of_int i
  | (Not _ | Op ((Or | And | Eq | Ne | Lt | Le | Gt | Ge), _, _)) as e -> Printf.sprintf "(if %s then 1 else 0)" (condition e)
  | If (c, yes, no) -> Printf.sprintf "(if %s then %s else %s)" (condition c) (ocaml yes) (ocaml no)
  | Op (op, a, b) -> Printf.sprintf "(%s %s %s)" (ocaml a) (match op with Mod -> "mod" | op -> word_of op) (ocaml b)

and condition = function
  | Not e -> Printf.sprintf "not %s" (condition e)
  | Op (((Or | And) as op), a, b) -> Printf.sprintf "(%s %s %s)" (condition a) (word_of op) (condition b)
  | Op (((Eq | Ne | Lt | Le | Gt | Ge) as op), a, b) -> Printf.sprintf "(%s %s %s)" (ocaml a) (match op with Eq -> "=" | Ne -> "<>" | op -> word_of op) (ocaml b)
  | e -> Printf.sprintf "(%s <> 0)" (ocaml e)

let to_ocaml t = Printf.sprintf "(fun (n : int) -> %s)" (ocaml t.expr)

let%fixture russian = "nplurals=3; plural=(n%10==1 && n%100!=11 ? 0 : n%10>=2 && n%10<=4 && (n%100<10 || n%100>=20) ? 1 : 2);"

let%test "a number has its form" =
  List.map (form (Result.get_ok (parse russian))) [ 1; 21; 11; 3; 12; 5; 0 ] = [ 0; 0; 2; 1; 2; 2; 2 ]
  && List.map (form one_or_many) [ 0; 1; -1; 2 ] = [ 1; 0; 0; 1 ]
  && List.map (form (Result.get_ok (parse "nplurals=1; plural=0;"))) [ 0; 1; 7 ] = [ 0; 0; 0 ]

let%test "it is written in either language" =
  let t = Result.get_ok (parse "nplurals=2; plural=(n > 1 && !(n%10==0));") in
  to_js t = "n=>+((n>1)&&!((n%10)==0))" && to_ocaml t = "(fun (n : int) -> (if ((n > 1) && not ((n mod 10) = 0)) then 1 else 0))"

let%test "what is no rule is told, and one that gives a form that is not there" =
  let wrong text = match parse text with Error why -> why | Ok _ -> "" in
  List.for_all (fun text -> Hunt_unit.contains (wrong text) "written like this") [ ""; "nplurals=2"; "nplurals=2; plural=(n != 1"; "nplurals=2; plural=system(1)" ]
  && Hunt_unit.contains (wrong "nplurals=2; plural=n;") "gives 2 the form 2"
