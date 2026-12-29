type t = { text : string; many : string option; context : string option; file : string; line : int }

let key said = Fennec_texts.key ?context:said.context said.text

(* a backslash at the end of a line leaves out the line's end and what the next one begins with *)
let read inner =
  let out = Buffer.create (String.length inner) and n = String.length inner in
  let rec go i =
    if i < n then
      if inner.[i] = '\\' && i + 1 < n && inner.[i + 1] = '\n' then blank (i + 2)
      else if inner.[i] = '\\' && i + 1 < n then (Buffer.add_string out (String.sub inner i 2); go (i + 2))
      else (Buffer.add_char out inner.[i]; go (i + 1))
  and blank i = if i < n && (inner.[i] = ' ' || inner.[i] = '\t') then blank (i + 1) else go i in
  go 0;
  let joined = Buffer.contents out in
  try Scanf.unescaped joined with Scanf.Scan_failure _ | Failure _ -> joined

type token = Word of string | Text of string | Sign of char

let is_letter = function 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '\'' -> true | _ -> false

(* The words, texts and signs of a file with the place of each, and what is said in comments left out. It has to know as much of OCaml as makes a
   quote one. *)
let tokens source =
  let n = String.length source in
  let at i = if i < n then source.[i] else '\000' in
  let found = ref [] in
  let add from token = found := (from, token) :: !found in
  let rec stop_of_text i = if i >= n then n else match source.[i] with '\\' -> stop_of_text (i + 2) | '"' -> i | _ -> stop_of_text (i + 1) in
  let rec find part i = if i + String.length part > n then n else if String.sub source i (String.length part) = part then i else find part (i + 1) in
  (* {|…|} and {name|…|name} *)
  let quoted i =
    let rec name j = match at j with 'a' .. 'z' | '_' -> name (j + 1) | '|' -> Some (String.sub source (i + 1) (j - i - 1), j + 1) | _ -> None in
    Option.map (fun (name, from) -> let close = "|" ^ name ^ "}" in let stop = find close from in (from, min n stop, min n (stop + String.length close))) (name (i + 1))
  in
  let char_at i = if at (i + 1) = '\\' then Some (min n (find "'" (i + 3) + 1)) else if at (i + 2) = '\'' && at (i + 1) <> '\'' then Some (i + 3) else None in
  let rec comment depth i =
    if i >= n then n
    else
      match source.[i] with
      | '(' when at (i + 1) = '*' -> comment (depth + 1) (i + 2)
      | '*' when at (i + 1) = ')' -> if depth = 1 then i + 2 else comment (depth - 1) (i + 2)
      | '"' -> comment depth (stop_of_text (i + 1) + 1)
      | '{' -> comment depth (match quoted i with Some (_, _, next) -> next | None -> i + 1)
      | '\'' -> comment depth (Option.value (char_at i) ~default:(i + 1))
      | _ -> comment depth (i + 1)
  in
  let rec go i =
    if i < n then
      match source.[i] with
      | ' ' | '\n' | '\t' | '\r' -> go (i + 1)
      | '(' when at (i + 1) = '*' && at (i + 2) <> ')' -> go (comment 1 (i + 2))
      | '"' ->
        let stop = min n (stop_of_text (i + 1)) in
        let inner = String.sub source (i + 1) (stop - i - 1) in
        add i (Text (if String.contains inner '\\' then read inner else inner));
        go (stop + 1)
      | '{' -> ( match quoted i with Some (from, stop, next) -> add i (Text (String.sub source from (stop - from))); go next | None -> add i (Sign '{'); go (i + 1))
      | '\'' -> ( match char_at i with Some next -> add i (Sign '\''); go next | None -> go (i + 1))
      | c when is_letter c ->
        let rec stop j = if is_letter (at j) then stop (j + 1) else j in
        let next = stop i in
        add i (Word (String.sub source i (next - i)));
        go next
      | c -> add i (Sign c); go (i + 1)
  in
  go 0;
  List.rev !found

(* what a value of a text is made of is of no interest here, but where it ends *)
let rec behind_an_argument = function
  | (_, Sign ('(' | '[' | '{')) :: rest -> behind_fields (inside 1 rest)
  | (_, Sign ('!' | '-')) :: rest -> behind_an_argument rest
  | (_, (Word _ | Text _ | Sign '\'')) :: rest -> behind_fields rest
  | rest -> rest

and inside depth = function
  | [] -> []
  | (_, Sign ('(' | '[' | '{')) :: rest -> inside (depth + 1) rest
  | (_, Sign (')' | ']' | '}')) :: rest -> if depth = 1 then rest else inside (depth - 1) rest
  | _ :: rest -> inside depth rest

and behind_fields = function (_, Sign '.') :: rest -> behind_an_argument rest | rest -> rest

let could_be_one source =
  let n = String.length source in
  let rec go i =
    match String.index_from_opt source i 't' with
    | None -> false
    | Some i when i + 2 < n && (i = 0 || not (is_letter source.[i - 1])) && (match source.[i + 1] with ' ' | '\n' | '"' | '\t' -> true | _ -> false) -> true
    | Some i -> i + 1 < n && go (i + 1)
  in
  n > 0 && go 0

(* a test and what only tests use end where the next definition begins, at the start of a line *)
let rec without_tests source = function
  | (_, Word "let") :: (_, Sign '%') :: (_, Word ("test" | "test_unit" | "prop" | "golden" | "fixture")) :: rest ->
    let rec behind = function (at, Word _) :: _ as rest when at > 0 && source.[at - 1] = '\n' -> without_tests source rest | _ :: rest -> behind rest | [] -> [] in
    behind rest
  | token :: rest -> token :: without_tests source rest
  | [] -> []

let in_text ~file source =
  if not (could_be_one source) then []
  else begin
    let line = ref 1 and counted = ref 0 in
    let line_of at =
      while !counted < at do
        if source.[!counted] = '\n' then incr line;
        incr counted
      done;
      !line
    in
    let rec arguments said = function
      | (_, Text text) :: rest -> arguments (if said.text = "" then { said with text } else said) rest
      | (_, Sign '~') :: (_, Word name) :: (_, Sign ':') :: ((_, Text text) :: rest as value) ->
        if name = "many" then arguments { said with many = Some text } rest
        else if name = "context" then arguments { said with context = Some text } rest
        else arguments said (behind_an_argument value)
      | (_, Sign '~') :: (_, Word _) :: (_, Sign ':') :: value -> arguments said (behind_an_argument value)
      | (_, Sign '~') :: (_, Word _) :: rest -> arguments said rest
      | _ -> said
    in
    let rec go before found = function
      | [] -> List.rev found
      | (at, Word "t") :: (((_, Text _) | (_, Sign '~')) :: _ as rest) when not (List.mem before [ Sign '.'; Sign '~'; Sign '?' ]) ->
        let said = arguments { text = ""; many = None; context = None; file; line = 0 } rest in
        go (Word "t") (if said.text = "" then found else { said with line = line_of at } :: found) rest
      | (_, token) :: rest -> go token found rest
    in
    go (Sign ' ') [] (without_tests source (tokens source))
  end

(* A module has no dot in its name: a.mlx.pp.ml, which lies beside a.mlx where dune builds, is what a preprocessor made, and not even text *)
let is_ours name =
  (match Filename.extension name with ".ml" | ".mlx" -> true | _ -> false)
  && (not (String.contains (Filename.remove_extension name) '.'))
  && name.[0] <> '_'

let%test "what a preprocessor made is not read" = List.filter is_ours [ "a.ml"; "a.mlx"; "a.mlx.pp.ml"; ".b.ml"; "_c.ml"; "d.mli" ] = [ "a.ml"; "a.mlx" ]

let sources places =
  let rec below path =
    match Sys.is_directory path with
    | exception Sys_error _ -> []
    | false -> if is_ours (Filename.basename path) then [ (path, In_channel.with_open_bin path In_channel.input_all) ] else []
    | true -> List.concat_map (fun name -> if name.[0] = '.' || name.[0] = '_' then [] else below (Filename.concat path name)) (List.sort compare (Array.to_list (Sys.readdir path)))
  in
  List.concat_map below places

let%test_unit "each text of a file, with its line" =
  let found = in_text ~file:"a.mlx" {|(* t "not this" *)
let view t = <p title=(t "Title")>{t "Hi {name}" ~name:(f (g ")") t.name) ~context:"greeting"}</p>
let x = t ~n:(List.length l) "{n} item" ~many:"{n} items" and c = '"' and y = t "a \"b\" \
   \n"
let%test "…" = view 1 = t "of a test"
let%fixture z = t "of a test, too"
and w = t {q|raw "one"|q} and z = X.t "no" and v = f ~t "no" and u = cut "no" and s = t t.text|} in
  Hunt_unit.check "all of them"
    (List.map (fun s -> (s.line, s.text, s.many, s.context)) found
    = [ (2, "Title", None, None); (2, "Hi {name}", None, Some "greeting"); (3, "{n} item", Some "{n} items", None); (3, "a \"b\" \n", None, None); (7, "raw \"one\"", None, None) ])
