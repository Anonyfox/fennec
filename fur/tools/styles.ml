let find_from text from part =
  let n = String.length part and last = String.length text in
  let rec at k i = k = n || (text.[i + k] = part.[k] && at (k + 1) i) in
  let rec go i = if i + n > last then None else if at 0 i then Some i else go (i + 1) in
  go from

let is_blank c = c = ' ' || c = '\n' || c = '\t' || c = '\r'
let slice text from until = String.sub text from (until - from)

(* ---- in the source ---- *)

let in_source source =
  let n = String.length source in
  let rec skip is i = if i < n && is source.[i] then skip is (i + 1) else i in
  let rec go from found =
    match find_from source from "[%%style" with
    | None -> List.rev found
    | Some at -> (
      let brace = skip is_blank (at + 8) in
      let bar = skip (fun c -> (c >= 'a' && c <= 'z') || c = '_') (brace + 1) in
      if bar < n && source.[brace] = '{' && source.[bar] = '|' then
        match find_from source (bar + 1) ("|" ^ slice source (brace + 1) bar ^ "}") with
        | Some close -> go close ((bar + 1, slice source (bar + 1) close) :: found)
        | None -> List.rev found
      else go (at + 8) found)
  in
  go 0 []

let scope styles = "fur-" ^ String.sub (Digest.to_hex (Digest.string (String.concat "\n" styles))) 0 6

(* ---- as much of CSS as it takes to find the selectors ---- *)

let rec after_string css quote i =
  if i >= String.length css then i else if css.[i] = '\\' then after_string css quote (i + 2) else if css.[i] = quote then i + 1 else after_string css quote (i + 1)

(* the first of these characters from [i] on that is in no string and no brackets, or the end *)
let rec next css is i =
  if i >= String.length css then String.length css
  else
    match css.[i] with
    | '\\' -> next css is (i + 2)
    | ('"' | '\'') as quote -> next css is (after_string css quote (i + 1))
    | c when is c -> i
    | '(' -> next css is (next css (( = ) ')') (i + 1) + 1)
    | '[' -> next css is (next css (( = ) ']') (i + 1) + 1)
    | '{' -> next css is (next css (( = ) '}') (i + 1) + 1)
    | _ -> next css is (i + 1)

let without_comments css =
  let b = Buffer.create (String.length css) in
  let rec go i =
    if i < String.length css then
      match css.[i] with
      | ('"' | '\'') as quote ->
        let close = min (String.length css) (after_string css quote (i + 1)) in
        Buffer.add_string b (slice css i close);
        go close
      | '/' when i + 1 < String.length css && css.[i + 1] = '*' -> Option.iter (fun close -> go (close + 2)) (find_from css (i + 2) "*/")
      | c -> Buffer.add_char b c; go (i + 1)
  in
  go 0;
  Buffer.contents b

(* [(".a, .b", Some "color: red")], and [("@import …;", None)] for what has no braces *)
let rules css =
  let n = String.length css in
  let rec go i found =
    let stop = next css (function '{' | ';' | '}' -> true | _ -> false) i in
    if stop >= n then List.rev found
    else
      match css.[stop] with
      | ';' -> go (stop + 1) ((String.trim (slice css i (stop + 1)), None) :: found)
      | '{' ->
        let close = next css (( = ) '}') (stop + 1) in
        go (close + 1) ((String.trim (slice css i stop), Some (slice css (stop + 1) close)) :: found)
      | _ -> go (stop + 1) found
  in
  go 0 []

let selectors list =
  let rec go i =
    let comma = next list (( = ) ',') i in
    String.trim (slice list i comma) :: (if comma < String.length list then go (comma + 1) else [])
  in
  go 0

(* the attribute stands before a pseudo-element, behind it no selector goes on; four of them have a single colon *)
let scoped_selector ~scope selector =
  let n = String.length selector in
  let rec pseudo_element i =
    let colon = next selector (( = ) ':') i in
    let is name = String.starts_with ~prefix:name (slice selector colon n) in
    if colon >= n then n else if List.exists is [ "::"; ":before"; ":after"; ":first-line"; ":first-letter" ] then colon else pseudo_element (colon + 1)
  in
  let at = pseudo_element 0 in
  Printf.sprintf "%s[data-fur=\"%s\"]%s" (slice selector 0 at) scope (slice selector at n)

let at_rules_of_rules = [ "@media"; "@supports"; "@container"; "@layer"; "@scope"; "@starting-style" ]

let scoped ~scope css =
  let rec sheet css = String.concat "\n" (List.filter_map rule (rules css))
  and rule = function
    | "", _ -> None
    | statement, None -> Some statement
    | head, Some body when head.[0] = '@' ->
      let name = String.lowercase_ascii (slice head 0 (next head (fun c -> is_blank c || c = '(') 0)) in
      Some (if List.mem name at_rules_of_rules then Printf.sprintf "%s {\n%s\n}" head (sheet body) else Printf.sprintf "%s { %s }" head (String.trim body))
    | head, Some body -> Some (Printf.sprintf "%s { %s }" (String.concat ", " (List.map (scoped_selector ~scope) (selectors head))) (String.trim body))
  in
  sheet (without_comments css)

(* ---- for e-mails ---- *)

(* one class or one element, [.card] or [p] *)
let is_simple selector =
  let name = if String.starts_with ~prefix:"." selector then slice selector 1 (String.length selector) else selector in
  name <> "" && String.for_all (function 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' | '_' -> true | _ -> false) name

let inline css =
  List.concat_map
    (function
      | head, Some body when String.trim body <> "" -> List.filter_map (fun s -> if is_simple s then Some (s, String.trim body) else None) (selectors head)
      | _ -> [])
    (rules (without_comments css))

(* the custom properties of :root *)
let properties css =
  let property declaration =
    match String.index_opt declaration ':' with
    | Some colon when String.starts_with ~prefix:"--" (String.trim declaration) ->
      Some (String.trim (slice declaration 0 colon), String.trim (slice declaration (colon + 1) (String.length declaration)))
    | _ -> None
  in
  let rec declarations body i =
    if i >= String.length body then []
    else
      let stop = next body (( = ) ';') i in
      slice body i stop :: declarations body (stop + 1)
  in
  let rec of_rules css =
    List.concat_map
      (function
        | head, Some body when List.mem ":root" (selectors head) -> List.filter_map property (declarations body 0)
        | head, Some body when String.starts_with ~prefix:"@layer" head -> of_rules body
        | _ -> [])
      (rules css)
  in
  of_rules (without_comments css)

(* [var(--name)] and [var(--name, other)] with the value of the property, which may have others in it *)
let rec resolved properties css =
  match find_from css 0 "var(" with
  | None -> css
  | Some at ->
    let n = String.length css in
    let close = next css (( = ) ')') (at + 4) in
    let name = String.trim (slice css (at + 4) (min close (next css (( = ) ',') (at + 4)))) in
    let rest = if close < n then slice css (close + 1) n else "" in
    let value =
      match List.assoc_opt name properties with
      | Some value -> resolved (List.remove_assoc name properties) value
      | None -> slice css at (min n (close + 1))
    in
    slice css 0 at ^ value ^ resolved properties rest

(* ---- the module ---- *)

let write ?(check = fun ~file:_ _ -> ()) ?tokens ~into folders =
  let properties = match tokens with Some sheet -> properties (Files.read sheet) | None -> [] in
  let sheets =
    List.concat_map
      (fun folder ->
        List.filter_map
          (fun file ->
            let file = Filename.concat folder file in
            let source = Files.read file in
            match in_source source with
            | [] -> None
            | styles ->
              List.iter (fun (at, css) -> check ~file (String.map (function '\n' -> '\n' | _ -> ' ') (String.sub source 0 at) ^ css)) styles;
              let styles = List.map snd styles in
              Some (scope styles, String.concat "\n" styles))
          (Files.mlx folder))
      folders
  in
  let rules (scope, css) = List.map (fun (selector, body) -> Printf.sprintf "  (%S, %S, %S);\n" scope selector (resolved properties body)) (inline css) in
  Files.write into
    (Printf.sprintf "(* The styles of the components. *)\nlet css = {furcss|%s|furcss}\n\nlet inline = [\n%s]\n"
       (String.concat "\n" (List.map (fun (scope, css) -> scoped ~scope css) sheets))
       (String.concat "" (List.concat_map rules sheets)))
