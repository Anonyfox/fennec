(* See diagnostics.mli. Turn dune's captured diagnostic TEXT into structured problems so the UI
   can render a clean, persistent code-frame instead of dumping raw output. The OCaml/dune format
   is a sequence of `File "…", line N, characters A-B:` blocks. A block that carries an
   Error:/Warning: line is a PROBLEM; a block WITHOUT one is a secondary location of the previous
   problem (e.g. a syntax error's "This '[' might be unmatched" hint, which points at a second
   spot but is the SAME one error) — so it's folded into that problem's [related], not counted as
   another error.

   A pragmatic scanner, not a grammar: anything it can't place is preserved verbatim by the caller
   (it shows [raw] when [parse] returns []), so an unrecognised format (scss, esbuild, a future
   dune) degrades to today's behaviour rather than losing information. *)

type severity = Error | Warning

type problem = {
  severity : severity;
  file : string;
  line : int;
  col : int; (* 1-based start column, 0 if unknown *)
  message : string; (* the Error:/Warning: text (may be multi-line) *)
  excerpt : string list; (* the source-frame lines dune printed for THIS problem (often empty) *)
  related : string list; (* secondary locations/hints belonging to this same problem *)
}

let find_sub (hay : string) (needle : string) : int option =
  let lh = String.length hay and ln = String.length needle in
  if ln = 0 then Some 0
  else
    let rec go i = if i + ln > lh then None else if String.sub hay i ln = needle then Some i else go (i + 1) in
    go 0

(* Without the colours that something around dune may force on it, also where it writes into a pipe. *)
let strip_ansi (s : string) : string =
  if not (String.contains s '\027') then s
  else begin
    let b = Buffer.create (String.length s) and n = String.length s and i = ref 0 in
    while !i < n do
      if s.[!i] = '\027' && !i + 1 < n && s.[!i + 1] = '[' then begin
        i := !i + 2;
        while !i < n && not (s.[!i] >= '@' && s.[!i] <= '~') do incr i done; (* CSI params … *)
        if !i < n then incr i (* … then the final byte *)
      end
      else (Buffer.add_char b s.[!i]; incr i)
    done;
    Buffer.contents b
  end

let starts_with s pfx =
  let lp = String.length pfx in
  String.length s >= lp && String.sub s 0 lp = pfx

(* first integer at or after [from] in [s] *)
let int_after s from =
  let n = String.length s and i = ref from in
  while !i < n && not (s.[!i] >= '0' && s.[!i] <= '9') do incr i done;
  let j = ref !i in
  while !j < n && s.[!j] >= '0' && s.[!j] <= '9' do incr j done;
  if !j > !i then int_of_string_opt (String.sub s !i (!j - !i)) else None

(* split a `File "<path>", line N, characters A-B:` line into the quoted PATH and the REST that
   follows the closing quote. The location fields are then read from REST, never the whole line —
   a path can itself contain the substring "line"/"characters" (e.g. timeline2/x.ml, char1/x.ml),
   and searching the whole line would lift the location out of the PATH and point the code frame
   at the wrong spot. *)
let split_at_path s =
  match String.index_opt s '"' with
  | None -> ("", s)
  | Some a -> (
    match String.index_from_opt s (a + 1) '"' with
    | Some b when b > a -> (String.sub s (a + 1) (b - a - 1), String.sub s (b + 1) (String.length s - b - 1))
    | _ -> ("", s))

(* A file of an app is compiled for the server and for the browser, so a mistake in it is told twice, by two compilers that say the same. *)
let once problems =
  let rec go seen = function
    | [] -> []
    | p :: rest ->
      let told = (p.severity, p.file, p.line, p.col, p.message) in
      if List.mem told seen then go seen rest else p :: go (told :: seen) rest
  in
  go [] problems

(* A route file IS a module of its app (dune's [include_subdirs qualified]): [web/apps/supply/pack.mlx] is
   the module [Pack] inside the app, so it SHADOWS a library module [Pack] for every file of that app.
   The compiler then says something true but baffling — "Unbound value Pack.price" about a function that
   plainly exists, or "Pack is an alias for … the current compilation unit". [shadow_hint] recognises the
   pattern and names the culprit: when an error in an app's file mentions module [M], and that app has a
   page [m.mlx]/[m.ml] or a route folder [m/] at its root, the problem gains a hint saying so. [exists] is
   the filesystem probe (paths as dune printed them, relative to the build root). *)
let module_in_message msg =
  let ident_from s i =
    let n = String.length s and j = ref i in
    while !j < n && (match s.[!j] with 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '_' | '\'' -> true | _ -> false) do incr j done;
    String.sub s i (!j - i)
  in
  let dotted prefix =
    match find_sub msg prefix with
    | Some k ->
      let start = k + String.length prefix in
      let m = ident_from msg start in
      let after = start + String.length m in
      if m <> "" && m.[0] >= 'A' && m.[0] <= 'Z' && after < String.length msg && msg.[after] = '.' then Some m else None
    | None -> None
  in
  let candidates =
    [ dotted "Unbound value "; dotted "Unbound module "; dotted "Unbound type constructor "; dotted "Unbound constructor ";
      dotted "Unbound record field " ]
  in
  match List.find_map Fun.id candidates with
  | Some m -> Some m
  | None -> (
    match (find_sub msg "The module ", find_sub msg "which is the current compilation unit") with
    | Some k, Some _ ->
      let m = ident_from msg (k + String.length "The module ") in
      if m <> "" then Some m else None
    | _ -> None)

(* the app root of a file under [<…>/web/apps/<app>/…], if it is one *)
let app_root file =
  match find_sub file "web/apps/" with
  | None -> None
  | Some k -> (
    let start = k + String.length "web/apps/" in
    match String.index_from_opt file start '/' with Some j -> Some (String.sub file 0 j) | None -> None)

let shadow_hint ~exists (p : problem) =
  if p.severity <> Error then p
  else
    match (module_in_message p.message, app_root p.file) with
    | Some m, Some root -> (
      let base = String.uncapitalize_ascii m in
      let page =
        List.find_opt (fun f -> exists (Filename.concat root f)) [ base ^ ".mlx"; base ^ ".ml"; base ]
      in
      match page with
      | Some f ->
        let page = Filename.concat root f in
        let hint =
          Printf.sprintf
            "hint: %s is a route of this app, so inside the app the name %s means that page — it shadows any \
             library module %s. Rename the page (or the library module)."
            page m m
        in
        { p with related = p.related @ [ hint ] }
      | None -> p)
    | _ -> p

let is_dune_file file = List.mem (Filename.basename file) [ "dune"; "dune.inc" ]

(* a line of the source as dune shows it: "12 | (rule" *)
let is_frame l =
  match String.index_opt l '|' with
  | Some i when i > 0 -> int_of_string_opt (String.trim (String.sub l 0 i)) <> None
  | _ -> false

(* who needed the target, a chain down to the alias: dune says it after a failed rule *)
let rec up_to_required_by = function
  | l :: _ when starts_with l "-> required by" -> []
  | l :: rest -> l :: up_to_required_by rest
  | [] -> []

let parse_raw (raw : string) : problem list =
  let lines = String.split_on_char '\n' (strip_ansi raw) |> Array.of_list in
  let n = Array.length lines in
  let problems = ref [] (* reversed *) and i = ref 0 in
  while !i < n do
    let l = lines.(!i) in
    if starts_with (String.trim l) "File \"" then begin
      let file, rest = split_at_path l in
      let line = match find_sub rest "line" with Some k -> Option.value ~default:0 (int_after rest (k + 4)) | None -> 0 in
      let col = match find_sub rest "characters" with Some k -> Option.value ~default:0 (Option.map (( + ) 1) (int_after rest (k + 10))) | None -> 0 in
      incr i;
      (* lines up to the next Error:/Warning:/File: *)
      let body = ref [] in
      while !i < n && (let t = String.trim lines.(!i) in (not (starts_with t "Error")) && (not (starts_with t "Warning")) && not (starts_with t "File \"")) do
        if String.trim lines.(!i) <> "" then body := lines.(!i) :: !body;
        incr i
      done;
      let body = List.rev !body in
      if !i < n && (starts_with (String.trim lines.(!i)) "Error" || starts_with (String.trim lines.(!i)) "Warning") then begin
        (* a PRIMARY problem: this block carries the Error/Warning message *)
        let severity = if starts_with (String.trim lines.(!i)) "Warning" then Warning else Error in
        let msg = Buffer.create 64 in
        Buffer.add_string msg (String.trim lines.(!i));
        incr i;
        (* the compiler indents a message's continuation lines (a [Hint:] alone sits at column 0); any
           other unindented line is another tool's output dune interleaved — e.g. js_of_ocaml's
           [Warning [missing-debug-event]] — and must not become part of the message (its identity) *)
        let continues l =
          String.trim l <> ""
          && (not (starts_with (String.trim l) "File \""))
          && (l.[0] = ' ' || l.[0] = '\t' || starts_with l "Hint")
        in
        while !i < n && continues lines.(!i) do
          let line = String.trim lines.(!i) in
          (* a hint is a line of its own, and the compiler's wide gap in it is none of ours *)
          if starts_with line "Hint" then
            Buffer.add_string msg ("\n" ^ String.concat " " (List.filter (( <> ) "") (String.split_on_char ' ' line)))
          else Buffer.add_string msg (" " ^ line);
          incr i
        done;
        problems := { severity; file; line; col; message = Buffer.contents msg; excerpt = body; related = [] } :: !problems
      end
      else if is_dune_file file then begin
        (* the rule of a command that failed, with some of its text, and then what the command printed. That is the mistake; it is
           empty when the command names a place itself, which follows *)
        let excerpt, said = List.partition is_frame (List.filter (fun l -> String.trim l <> "") (up_to_required_by body)) in
        if said <> [] then problems := { severity = Error; file; line; col; message = String.concat "\n" said; excerpt; related = [] } :: !problems
      end
      else begin
        (* a SECONDARY location (no Error/Warning) — fold into the previous problem *)
        let note = Printf.sprintf "%s:%d" file line :: List.map String.trim body in
        match !problems with
        | prev :: rest -> problems := { prev with related = prev.related @ note } :: rest
        | [] -> problems := { severity = Error; file; line; col; message = ""; excerpt = body; related = [] } :: !problems
      end
    end
    else incr i
  done;
  once (List.rev !problems)

let parse ?(exists = Sys.file_exists) (raw : string) : problem list = List.map (shadow_hint ~exists) (parse_raw raw)

let%test_unit "parse: single error diagnostic" =
  let chk = Hunt_unit.check in
  let sample =
    "File \"web/apps/main/index.mlx\", line 11, characters 8-16:\n\
    \  11 |     <h1>{greeting}</h1>\n\
    \             ^^^^^^^^\n\
     Error: Unbound value greeting\n"
  in
  let ps = parse sample in
  chk "one problem parsed" (List.length ps = 1);
  match ps with
  | [ p ] ->
    chk "file" (p.file = "web/apps/main/index.mlx");
    chk "line" (p.line = 11);
    chk "col is 1-based (characters 8 -> col 9)" (p.col = 9);
    chk "severity Error" (p.severity = Error);
    chk "message captured" (Hunt_unit.contains p.message "Unbound value greeting");
    chk "excerpt kept" (List.length p.excerpt >= 1)
  | _ -> chk "expected one problem" false

let%test "ANSI-wrapped diagnostic parses" =
  let coloured = "\027[1mFile \"a.ml\", line 3, characters 0-1:\027[0m\nError: oops\n" in
  match parse coloured with [ p ] -> p.file = "a.ml" && p.line = 3 | _ -> false

let%test "warning severity" =
  let warn = "File \"b.ml\", line 1, characters 0-1:\nWarning 26 [unused-var]: unused variable x\n" in
  match parse warn with [ p ] -> p.severity = Warning | _ -> false

let%test_unit "path with 'line' substring -> correct fields" =
  let chk = Hunt_unit.check in
  let trapline = "File \"web/timeline2/x.ml\", line 7, characters 9-16:\nError: boom\n" in
  match parse trapline with
  | [ p ] ->
    chk "path with 'line' substring -> real line 7" (p.line = 7);
    chk "path with 'line' substring -> real col 10" (p.col = 10);
    chk "path with 'line' substring -> file intact" (p.file = "web/timeline2/x.ml")
  | _ -> chk "expected one problem" false

let%test_unit "path with 'characters' substring -> correct fields" =
  let chk = Hunt_unit.check in
  let trapchars = "File \"src/characters3/y.ml\", line 4, characters 2-3:\nError: boom\n" in
  match parse trapchars with
  | [ p ] ->
    chk "path with 'characters' substring -> real line 4" (p.line = 4);
    chk "path with 'characters' substring -> real col 3" (p.col = 3)
  | _ -> chk "expected one problem" false

let%test "unrecognised text -> []" =
  parse "ld: symbol not found\nmake: *** error" = []

let%test "empty -> []" =
  parse "" = []

let%test "a message ends where another tool's unindented output begins; a Hint still belongs to it" =
  let raw =
    "File \"hero.mlx\", line 39, characters 28-32:\n\
     Error: The value make has type tagline:string -> unit\n\
     \       but an expression was expected of type unit\n\
     Hint:   Did you mean make_?\n\
     Warning [missing-debug-event]: '--source-map' is enabled but the bytecode program was compiled with no debugging information.\n"
  in
  match parse raw with
  | [ p ] ->
    p.message = "Error: The value make has type tagline:string -> unit but an expression was expected of type unit\nHint: Did you mean make_?"
  | _ -> false

let%test_unit "a page that shadows a library module gets a hint naming it" =
  let chk = Hunt_unit.check in
  let exists f = f = "examples/shop/web/apps/supply/pack.mlx" || f = "examples/shop/web/apps/supply/orders" in
  let hinted raw =
    match parse ~exists raw with [ p ] -> List.exists (fun r -> Hunt_unit.contains r "shadows") p.related | _ -> false
  in
  chk "Unbound value Pack.price in a sibling file"
    (hinted "File \"examples/shop/web/apps/supply/here.ml\", line 15, characters 14-24:\nError: Unbound value Pack.price\n");
  chk "the page referencing its namesake"
    (hinted
       "File \"examples/shop/web/apps/supply/pack.mlx\", line 1, characters 15-25:\nError: The module Pack is an alias for module Supply_app__Pack, which is the current compilation unit\n");
  chk "a route FOLDER shadows too"
    (hinted "File \"examples/shop/web/apps/supply/cart.mlx\", line 3, characters 0-5:\nError: Unbound value Orders.recent\n");
  chk "no page of that name: no hint"
    (not (hinted "File \"examples/shop/web/apps/supply/here.ml\", line 15, characters 14-24:\nError: Unbound value Money.formatx\n"));
  chk "outside an app: no hint"
    (not (hinted "File \"examples/shop/workflows/pack.ml\", line 1, characters 0-1:\nError: Unbound value Pack.price\n"))

(* a stylesheet's mistake, as dune prints it: the rule, what [fennec build] said, who needed it *)
let%test_unit "parse: a failed rule is told by what its command printed" =
  let chk = Hunt_unit.check in
  let rule said =
    "File \"/r/_build/fastdev.noindex/default/_web/made/dune.inc\", line 12, characters 0-314:\n\
     12 | (rule\n\
     13 |  (target web.css)\n\
     14 |  (action (run %{bin:fennec} build --out-name web.css)))\n" ^ said
    ^ "-> required by\n   /r/_build/fastdev.noindex/default/_web/run/web.css\n-> required by alias dev in dune:50\n"
  in
  (match parse (rule "File \"web/theme.css\", line 3, characters 8-9:\n3 | .a { b: ; }\n            ^\nError: Unexpected token Semicolon\n") with
   | [ p ] ->
     chk "the command's place, not the rule's" (p.file = "web/theme.css" && p.line = 3 && p.col = 9);
     chk "its message, without the chain" (p.message = "Error: Unexpected token Semicolon" && p.related = [])
   | _ -> chk "one problem" false);
  match parse (rule "fennec build: input not found: main.ts\n") with
  | [ p ] -> chk "a command that names no place" (p.message = "fennec build: input not found: main.ts" && List.length p.excerpt = 3)
  | _ -> chk "one problem" false

let count problems =
  List.fold_left (fun (e, w) p -> match p.severity with Error -> (e + 1, w) | Warning -> (e, w + 1)) (0, 0) problems

let%test "count = (1 error, 0 warnings)" =
  let sample =
    "File \"web/apps/main/index.mlx\", line 11, characters 8-16:\n\
    \  11 |     <h1>{greeting}</h1>\n\
    \             ^^^^^^^^\n\
     Error: Unbound value greeting\n"
  in
  count (parse sample) = (1, 0)

let%test_unit "multi-location syntax error is ONE problem" =
  let chk = Hunt_unit.check in
  let syntax =
    "File \"layout.mlx\", line 13, characters 5-7:\n\
     Error: Syntax error: ']' expected\n\
     File \"layout.mlx\", line 7, characters 15-16:\n\
    \  This '[' might be unmatched\n"
  in
  let sp = parse syntax in
  chk "a multi-location syntax error is ONE problem" (List.length sp = 1);
  chk "and counts as ONE error (not two)" (count sp = (1, 0));
  match sp with
  | [ p ] ->
    chk "primary location is line 13" (p.line = 13);
    chk "the secondary location is folded into related"
      (List.exists (fun s -> Hunt_unit.contains s "might be unmatched") p.related)
  | _ -> chk "expected one problem" false

let%test "what both sides say of a file counts once" =
  let twice = "File \"web/components/counter.mlx\", line 23, characters 35-38:\nError: <span> has no attribute bogus.\n" in
  count (parse (twice ^ twice)) = (1, 0)

let%test "two real errors -> count (2,0)" =
  let two = "File \"a.ml\", line 1, characters 0-1:\nError: one\nFile \"b.ml\", line 2, characters 0-1:\nError: two\n" in
  count (parse two) = (2, 0)
