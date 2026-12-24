(* Extract scoped [%%style] blocks from component .mlx files and emit ONE OCaml module. Two views of the
   SAME styles, both scoped under each component's data-fur hash (the hash the Fur ppx stamps on its
   elements):
     - [css]    : the scoped stylesheet string the server inlines into the document <style> (web).
     - [inline] : a flat [(scope, selector-key, declarations)] list for the SIMPLE rules (a single class
                  or a bare tag), which the email inliner ([Fur_email]) merges into [style=] attributes —
                  because email clients ignore <style>. Complex selectors (descendant, pseudo, …) stay in
                  [css] only; they're left to the <style> for clients that honor it.
   So a component's styles, authored once, drive BOTH web (<style>) and email (inlined) with no new source.

   usage: style_extract <out.ml> <dir>...   (dirs scanned recursively for *.mlx) *)
let read f = In_channel.with_open_bin f In_channel.input_all
let find s sub from =
  let n = String.length s and m = String.length sub in
  let rec go i = if i + m > n then -1 else if String.sub s i m = sub then i else go (i + 1) in
  go from
(* the text between the delimiters, and where it begins *)
let between src d =
  let o = "{" ^ d ^ "|" and c = "|" ^ d ^ "}" in
  let i = find src o 0 in
  if i < 0 then None
  else
    let from = i + String.length o in
    let j = find src c from in
    if j < 0 then None else Some (from, String.sub src from (j - from))
(* Delimiters in attribute values and functional pseudo-classes are part of
   their selector. Only top-level commas separate subjects. *)
let selector_bounds selectors =
  let n = String.length selectors in
  let rec scan start pseudo depth quote i acc =
    let finish stop =
      let subject = String.sub selectors start (stop - start) in
      subject, Option.map (fun p -> p - start) pseudo
    in
    if i = n then List.rev (finish n :: acc)
    else match selectors.[i], quote with
      | '\\', _ -> scan start pseudo depth quote (min n (i + 2)) acc
      | c, Some q -> scan start pseudo depth (if c = q then None else quote) (i+1) acc
      | ('"' | '\'') as c, None -> scan start pseudo depth (Some c) (i+1) acc
      | ('[' | '('), None -> scan start pseudo (depth+1) None (i+1) acc
      | (']' | ')'), None -> scan start pseudo (max 0 (depth-1)) None (i+1) acc
      | ',', None when depth = 0 -> scan (i+1) None 0 None (i+1) (finish i :: acc)
      | ':', None when depth = 0 && pseudo = None && i+1 < n && selectors.[i+1] = ':' ->
          scan start (Some i) depth None (i+2) acc
      | _ -> scan start pseudo depth quote (i+1) acc
  in scan 0 None 0 None 0 []

(* drop /* comments */ (outside strings) — a comment holding a brace must not unbalance the parse *)
let strip_comments css =
  let n = String.length css and b = Buffer.create (String.length css) in
  let rec go i quote =
    if i >= n then ()
    else
      match (css.[i], quote) with
      | '\\', _ when i + 1 < n -> Buffer.add_char b css.[i]; Buffer.add_char b css.[i + 1]; go (i + 2) quote
      | c, Some q -> Buffer.add_char b c; go (i + 1) (if c = q then None else quote)
      | ('"' | '\'') as c, None -> Buffer.add_char b c; go (i + 1) (Some c)
      | '/', None when i + 1 < n && css.[i + 1] = '*' -> (
        match find css "*/" (i + 2) with -1 -> () | j -> go (j + 2) None)
      | c, None -> Buffer.add_char b c; go (i + 1) None
  in
  go 0 None;
  Buffer.contents b

(* the top-level blocks of a stylesheet: [(prelude, Some body)] for [prelude { body }] — braces matched,
   so an at-rule's body keeps its own nested rules — and [(statement, None)] for a bodiless [@x …;] *)
let blocks css =
  let n = String.length css in
  (* the next [stops] char at bracket depth 0, outside strings *)
  let rec scan i quote depth stops =
    if i >= n then None
    else
      match (css.[i], quote) with
      | '\\', _ -> scan (i + 2) quote depth stops
      | c, Some q -> scan (i + 1) (if c = q then None else quote) depth stops
      | ('"' | '\''), None -> scan (i + 1) (Some css.[i]) depth stops
      | ('(' | '['), None -> scan (i + 1) None (depth + 1) stops
      | (')' | ']'), None -> scan (i + 1) None (max 0 (depth - 1)) stops
      | c, None when depth = 0 && List.mem c stops -> Some (i, c)
      | _ -> scan (i + 1) None depth stops
  in
  let rec close i quote depth =
    if i >= n then n
    else
      match (css.[i], quote) with
      | '\\', _ -> close (i + 2) quote depth
      | c, Some q -> close (i + 1) (if c = q then None else quote) depth
      | ('"' | '\''), None -> close (i + 1) (Some css.[i]) depth
      | '{', None -> close (i + 1) None (depth + 1)
      | '}', None -> if depth = 0 then i else close (i + 1) None (depth - 1)
      | _ -> close (i + 1) None depth
  in
  let rec go i acc =
    match scan i None 0 [ '{'; ';'; '}' ] with
    | None -> List.rev acc
    | Some (j, ';') -> go (j + 1) ((String.trim (String.sub css i (j - i + 1)), None) :: acc)
    | Some (j, '}') -> go (j + 1) acc (* a stray closer: skip it *)
    | Some (j, _) ->
      let k = close (j + 1) None 0 in
      let body = String.sub css (j + 1) (max 0 (k - j - 1)) in
      go (k + 1) ((String.trim (String.sub css i (j - i)), Some body) :: acc)
  in
  go 0 []

(* the at-rule's name, lowercased: ["@media (x)"] → ["media"] *)
let at_name prelude =
  let n = String.length prelude in
  let rec stop i = if i < n && (match prelude.[i] with 'a' .. 'z' | 'A' .. 'Z' | '-' -> true | _ -> false) then stop (i + 1) else i in
  String.lowercase_ascii (String.sub prelude 1 (stop 1 - 1))

(* at-rules whose body is more RULES (scoped recursively) — every other block at-rule (@keyframes,
   @font-face, @page, @property …) holds keyframes/descriptors, not selectors, and passes through as is *)
let conditional = [ "media"; "supports"; "container"; "layer"; "scope"; "starting-style" ]

(* suffix every selector with [data-fur="<scope>"] so a component's rules only hit its own elements.
   Flat rules (no scss nesting) — matches the inline-styles contract — inside any depth of conditional
   at-rules ([@media], [@supports], [@container] …), whose own prelude is never stamped. *)
let rec scope_css scope css =
  blocks (strip_comments css)
  |> List.filter_map (fun (prelude, body) ->
         match body with
         | None -> if prelude = "" then None else Some prelude
         | Some _ when prelude = "" -> None
         | Some body when prelude.[0] = '@' ->
           if List.mem (at_name prelude) conditional then Some (Printf.sprintf "%s {\n%s\n}" prelude (scope_css scope body))
           else Some (Printf.sprintf "%s { %s }" prelude (String.trim body))
         | Some body ->
           let decls = String.trim body in
           let sels =
             selector_bounds prelude
             |> List.map (fun (selector, pseudo) ->
                  let stamp = Printf.sprintf "[data-fur=\"%s\"]" scope in
                  match pseudo with
                  | None -> String.trim selector ^ stamp
                  | Some i -> String.trim (String.sub selector 0 i ^ stamp ^
                        String.sub selector i (String.length selector - i)))
             |> String.concat ", "
           in
           Some (Printf.sprintf "%s { %s }" sels decls))
  |> String.concat "\n"

(* A selector the runtime inliner can key on without a CSS engine: a single class [.foo] -> ["foo"], or a
   bare tag [div] -> ["div"]. Anything else (descendant, pseudo, attribute, #id, compound) -> None and is
   left to the scoped <style>. This is the "flat selectors" half of the inline-styles contract. *)
let simple_key sel =
  let s = String.trim sel in
  let ident s =
    s <> ""
    && String.for_all
         (fun c ->
           (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') || c = '-')
         s
  in
  if String.length s >= 2 && s.[0] = '.' then
    let c = String.sub s 1 (String.length s - 1) in
    if ident c then Some c else None
  else if ident s then Some s
  else None

(* the flat (scope, key, decls) rules for the SIMPLE selectors in one component's raw [%%style] css *)
let inline_rules scope css =
  blocks (strip_comments css)
  |> List.concat_map (fun (sel, body) ->
         match body with
         | None -> []
         | Some _ when String.trim sel = "" || sel.[0] = '@' -> [] (* an email client honours no @media *)
         | Some body ->
           let decls = String.trim body in
           if decls = "" then []
           else
             selector_bounds sel
             |> List.filter_map (fun (s, _) ->
                    match simple_key s with Some key -> Some (scope, key, decls) | None -> None))

(* replace [var(<name>)] / [var(<name>, fallback)] with [value] ([name] keeps its leading [--]). Email
   clients (Outlook) can't resolve custom properties, so the brand is baked to a literal at BUILD time. *)
let subst_var name value s =
  let needle = "var(" ^ name in
  let nlen = String.length needle and n = String.length s in
  let buf = Buffer.create n in
  let i = ref 0 in
  while !i < n do
    if
      !i + nlen <= n
      && String.sub s !i nlen = needle
      && (!i + nlen = n || match s.[!i + nlen] with ')' | ',' | ' ' -> true | _ -> false)
    then
      match String.index_from_opt s (!i + nlen) ')' with
      | Some close ->
        Buffer.add_string buf value;
        i := close + 1
      | None ->
        Buffer.add_char buf s.[!i];
        incr i
    else begin
      Buffer.add_char buf s.[!i];
      incr i
    end
  done;
  Buffer.contents buf

let resolve tokens s = List.fold_left (fun s (name, value) -> subst_var name value s) s tokens

(* the [--x: value] custom properties from a stylesheet's [:root] block (plain CSS) — the app's brand,
   the single source of truth, so nothing has to be re-declared in userland *)
let root_tokens css =
  let i = find css ":root" 0 in
  if i < 0 then []
  else
    match String.index_from_opt css i '{' with
    | None -> []
    | Some o -> (
      match String.index_from_opt css o '}' with
      | None -> []
      | Some c ->
        String.sub css (o + 1) (c - o - 1)
        |> String.split_on_char ';'
        |> List.filter_map (fun decl ->
               match String.index_opt decl ':' with
               | None -> None
               | Some k ->
                 let name = String.trim (String.sub decl 0 k) in
                 let value = String.trim (String.sub decl (k + 1) (String.length decl - k - 1)) in
                 if String.length name >= 2 && name.[0] = '-' && name.[1] = '-' then Some (name, value)
                 else None))

(* the styles where they stand in the file, everything before them blank: what is wrong in a line of this is wrong in that
   line of the file *)
let in_place src from css = String.map (function '\n' -> '\n' | _ -> ' ') (String.sub src 0 from) ^ css

let extract ~check path =
  let src = read path in
  match match between src "scss" with Some c -> Some c | None -> between src "css" with
  | None -> None
  | Some (from, css) ->
    check ~file:path (in_place src from css);
    let scope = "fur-" ^ String.sub (Digest.to_hex (Digest.string css)) 0 6 in
    Some (scope_css scope css, inline_rules scope css)
let rec mlx_files dir =
  Sys.readdir dir |> Array.to_list |> List.sort compare
  |> List.concat_map (fun n ->
         let f = Filename.concat dir n in
         if Filename.check_suffix n ".mlx" then [ f ]
         (* dune's own [x.mlx.ml] come and go here: gone since the listing is no directory *)
         else if (try Sys.is_directory f with Sys_error _ -> false) then mlx_files f
         else [])
(* usage: style_extract <out.ml> [--tokens <stylesheet-with-:root>] <dir>...  — [--tokens] supplies the
   app's brand :root for build-time var() resolution in the email [inline] rules. *)
(* the tool entry — [argv] is the full argument list (program/subcommand name matched as [_]). Called by
   the standalone [style_extract.exe] wrapper AND by [fennec style-extract]. *)
(* Extract every component's [%%style] under [dirs] into ONE module [out]: the concatenated scoped
   CSS plus a [(scope, key, decls)] inline table with var(--brand) resolved at build time against
   [tokens_sheet] (the app's :root sheet, if any). [check] sees each component's own sheet, in the lines of its file: what is
   put together here is not parsed again before a browser does. Called by `fennec style-extract`. *)
let run ~check ~out ~tokens_sheet ~dirs =
  let tokens = match tokens_sheet with Some f -> root_tokens (read f) | None -> [] in
  let extracted = List.concat_map mlx_files dirs |> List.filter_map (extract ~check) in
  let css = List.map fst extracted |> String.concat "\n" in
  (* var(--brand) is resolved to a literal HERE (build time) against the app's :root, so the runtime apply
     carries no tokens and email clients get a real value *)
  let inline =
    List.concat_map snd extracted
    |> List.map (fun (s, k, d) -> Printf.sprintf "  (%S, %S, %S);" s k (resolve tokens d))
    |> String.concat "\n"
  in
  Out_channel.with_open_bin out (fun oc ->
      Out_channel.output_string oc
        (Printf.sprintf
           "(* GENERATED — inlined, scoped component styles. do not edit. *)\n\
            let css = {furcss|%s|furcss}\n\n\
            (* (scope, selector-key, declarations) for SIMPLE rules, var() resolved against the app brand —\n\
           \   the app installs this once via [Fur_email.install] (like it passes [~styles] for the web),\n\
           \   then [Fur_email.to_email] needs nothing per render. Complex selectors live in [css] only. *)\n\
            let inline = [\n%s\n]\n"
           css inline))

(* ──── tests ──── *)

(* the scope stamp lands BEFORE a pseudo-element (Chrome ignores [::after[data-fur]]) and commas
   inside an attribute value or a functional pseudo-class never split a selector *)
let%test "scope_css: stamp before ::pseudo-element; nested commas stay in their selector" =
  scope_css "x" "details[open] > summary::after, :is(.a, .b)[title='::'] { color:red }"
  = "details[open] > summary[data-fur=\"x\"]::after, :is(.a, .b)[title='::'][data-fur=\"x\"] { color:red }"

let%test "inline_rules: a complex :is() subject is skipped, a plain class is inlined" =
  inline_rules "x" ":is(.a,.b,.c), .plain { color:red }" = [ ("x", "plain", "color:red") ]

(* a conditional at-rule keeps its prelude unstamped and scopes the rules inside it — and, the bug this
   pins, every rule AFTER it survives (the old flat splitter stamped the @media prelude and lost a brace,
   so the browser dropped the rest of the sheet) *)
let%test "scope_css: @media scopes the rules inside it and the rules after it survive" =
  scope_css "x" ".a { color: red }\n@media (max-width: 640px) { .b { display: none } .c, .d { gap: 1px } }\n.e { top: 0 }"
  = ".a[data-fur=\"x\"] { color: red }\n@media (max-width: 640px) {\n.b[data-fur=\"x\"] { display: none }\n.c[data-fur=\"x\"], .d[data-fur=\"x\"] { gap: 1px }\n}\n.e[data-fur=\"x\"] { top: 0 }"

let%test "scope_css: @keyframes passes through untouched; comments never unbalance the parse" =
  scope_css "x" "/* a { brace */ @keyframes spin { from { rotate: 0 } to { rotate: 1turn } } .s { animation: spin 1s }"
  = "@keyframes spin { from { rotate: 0 } to { rotate: 1turn } }\n.s[data-fur=\"x\"] { animation: spin 1s }"

let%test "in_place: a style keeps the line and the column it has in its file" =
  let src = "let a = 1\n[%%style {scss|.a { b: c }\n.d {} |scss}]" in
  match between src "scss" with
  | Some (from, css) -> in_place src from css = "         \n               .a { b: c }\n.d {} "
  | None -> false

let%test "inline_rules: rules inside @media never reach the email inliner" =
  inline_rules "x" ".a { color: red } @media print { .b { color: blue } }" = [ ("x", "a", "color: red") ]
