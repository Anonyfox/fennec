(* A tiny SAFE Markdown subset. See markdown.mli. Pure OCaml so it runs on the server AND in the browser
   (the desk editor preview). The security posture is escape-FIRST: [escape] runs before any parsing, so
   raw HTML in the source is inert; only the tags emitted here are live. *)

let escape (s : string) : string =
  let b = Buffer.create (String.length s + 8) in
  String.iter
    (fun c ->
      match c with
      | '&' -> Buffer.add_string b "&amp;"
      | '<' -> Buffer.add_string b "&lt;"
      | '>' -> Buffer.add_string b "&gt;"
      | '"' -> Buffer.add_string b "&quot;"
      | c -> Buffer.add_char b c)
    s;
  Buffer.contents b

(* only http/https/mailto/anchor/relative links survive — a javascript: URL is dropped (rendered as plain
   text). [u] here is already HTML-escaped, so ':' etc. are intact for the scheme check. *)
let is_safe_url (u : string) : bool =
  let starts p = String.length u >= String.length p && String.sub u 0 (String.length p) = p in
  starts "http://" || starts "https://" || starts "mailto:" || starts "/" || starts "#"
  || not (String.contains u ':')

(* inline spans over ALREADY-ESCAPED text: `code`, **bold**, *italic* / _italic_, [text](url). Non-nesting
   (bold/italic content is not re-parsed) — the smallest correct thing for a toy. *)
let inline (s : string) : string =
  let n = String.length s in
  let b = Buffer.create (n + 8) in
  let i = ref 0 in
  let find sub from =
    let sl = String.length sub in
    let rec go k = if k + sl > n then -1 else if String.sub s k sl = sub then k else go (k + 1) in
    go from
  in
  while !i < n do
    let c = s.[!i] in
    if c = '`' then (
      match find "`" (!i + 1) with
      | -1 -> Buffer.add_char b '`'; incr i
      | j ->
        Buffer.add_string b "<code>"; Buffer.add_string b (String.sub s (!i + 1) (j - !i - 1));
        Buffer.add_string b "</code>"; i := j + 1)
    else if c = '*' && !i + 1 < n && s.[!i + 1] = '*' then (
      match find "**" (!i + 2) with
      | -1 -> Buffer.add_string b "**"; i := !i + 2
      | j ->
        Buffer.add_string b "<strong>"; Buffer.add_string b (String.sub s (!i + 2) (j - !i - 2));
        Buffer.add_string b "</strong>"; i := j + 2)
    else if c = '*' || c = '_' then (
      let d = String.make 1 c in
      match find d (!i + 1) with
      | -1 -> Buffer.add_char b c; incr i
      | j ->
        Buffer.add_string b "<em>"; Buffer.add_string b (String.sub s (!i + 1) (j - !i - 1));
        Buffer.add_string b "</em>"; i := j + 1)
    else if c = '[' then (
      match find "]" (!i + 1) with
      | rb when rb >= 0 && rb + 1 < n && s.[rb + 1] = '(' -> (
        match find ")" (rb + 2) with
        | -1 -> Buffer.add_char b '['; incr i
        | rp ->
          let text = String.sub s (!i + 1) (rb - !i - 1) in
          let url = String.sub s (rb + 2) (rp - rb - 2) in
          (if is_safe_url url then (
             Buffer.add_string b (Printf.sprintf {|<a href="%s">|} url);
             Buffer.add_string b text; Buffer.add_string b "</a>")
           else Buffer.add_string b text);
          i := rp + 1)
      | _ -> Buffer.add_char b '['; incr i)
    else (Buffer.add_char b c; incr i)
  done;
  Buffer.contents b

let starts_with (line : string) (p : string) =
  String.length line >= String.length p && String.sub line 0 (String.length p) = p

(* an ordered-list item "N. rest" → Some rest *)
let ol_item (l : string) : string option =
  let n = String.length l in
  let k = ref 0 in
  while !k < n && l.[!k] >= '0' && l.[!k] <= '9' do incr k done;
  if !k > 0 && !k + 1 < n && l.[!k] = '.' && l.[!k + 1] = ' ' then Some (String.sub l (!k + 2) (n - !k - 2))
  else None

let block_line (l : string) : string = inline (escape l)

let to_html (src : string) : string =
  let lines = Array.of_list (String.split_on_char '\n' src) in
  let n = Array.length lines in
  let b = Buffer.create (String.length src + 64) in
  let i = ref 0 in
  let cur () = String.trim lines.(!i) in
  let special l =
    let l = String.trim l in
    l = "" || starts_with l "```" || starts_with l "# " || starts_with l "## " || starts_with l "### "
    || starts_with l "- " || starts_with l "* " || starts_with l "> " || l = "---" || l = "***"
    || ol_item l <> None
  in
  while !i < n do
    let t = cur () in
    if t = "" then incr i
    else if starts_with t "```" then (
      incr i;
      Buffer.add_string b "<pre><code>";
      while !i < n && String.trim lines.(!i) <> "```" do
        Buffer.add_string b (escape lines.(!i)); Buffer.add_char b '\n'; incr i
      done;
      if !i < n then incr i;
      Buffer.add_string b "</code></pre>\n")
    else if t = "---" || t = "***" then (Buffer.add_string b "<hr/>\n"; incr i)
    else if starts_with t "### " then (Buffer.add_string b ("<h3>" ^ block_line (String.sub t 4 (String.length t - 4)) ^ "</h3>\n"); incr i)
    else if starts_with t "## " then (Buffer.add_string b ("<h2>" ^ block_line (String.sub t 3 (String.length t - 3)) ^ "</h2>\n"); incr i)
    else if starts_with t "# " then (Buffer.add_string b ("<h1>" ^ block_line (String.sub t 2 (String.length t - 2)) ^ "</h1>\n"); incr i)
    else if starts_with t "> " then (
      let acc = Buffer.create 64 in
      while !i < n && starts_with (cur ()) "> " do
        let l = cur () in
        Buffer.add_string acc (String.sub l 2 (String.length l - 2)); Buffer.add_char acc ' '; incr i
      done;
      Buffer.add_string b ("<blockquote><p>" ^ block_line (String.trim (Buffer.contents acc)) ^ "</p></blockquote>\n"))
    else if starts_with t "- " || starts_with t "* " then (
      Buffer.add_string b "<ul>\n";
      while !i < n && (let l = cur () in starts_with l "- " || starts_with l "* ") do
        let l = cur () in
        Buffer.add_string b ("<li>" ^ block_line (String.sub l 2 (String.length l - 2)) ^ "</li>\n"); incr i
      done;
      Buffer.add_string b "</ul>\n")
    else if ol_item t <> None then (
      Buffer.add_string b "<ol>\n";
      while !i < n && ol_item (cur ()) <> None do
        (match ol_item (cur ()) with Some it -> Buffer.add_string b ("<li>" ^ block_line it ^ "</li>\n") | None -> ());
        incr i
      done;
      Buffer.add_string b "</ol>\n")
    else (
      let acc = Buffer.create 64 in
      while !i < n && not (special lines.(!i)) do
        Buffer.add_string acc (String.trim lines.(!i)); Buffer.add_char acc ' '; incr i
      done;
      Buffer.add_string b ("<p>" ^ block_line (String.trim (Buffer.contents acc)) ^ "</p>\n"))
  done;
  Buffer.contents b

let words (s : string) : string list =
  s |> String.map (fun c -> if c = '\n' || c = '\t' then ' ' else c)
  |> String.split_on_char ' ' |> List.filter (fun w -> w <> "")

let reading_minutes (s : string) : int = max 1 ((List.length (words s) + 199) / 200)

(* strip tags + decode the handful of entities we emit, for a plain-text teaser *)
let strip_tags (html : string) : string =
  let n = String.length html in
  let b = Buffer.create n in
  let i = ref 0 in
  while !i < n do
    (if html.[!i] = '<' then (while !i < n && html.[!i] <> '>' do incr i done; if !i < n then incr i)
     else (Buffer.add_char b html.[!i]; incr i))
  done;
  let s = Buffer.contents b in
  let repl find rep s =
    let fl = String.length find and sl = String.length s in
    let out = Buffer.create sl and j = ref 0 in
    while !j < sl do
      if !j + fl <= sl && String.sub s !j fl = find then (Buffer.add_string out rep; j := !j + fl)
      else (Buffer.add_char out s.[!j]; incr j)
    done;
    Buffer.contents out
  in
  s |> repl "&amp;" "&" |> repl "&lt;" "<" |> repl "&gt;" ">" |> repl "&quot;" "\""

let excerpt ?(words = 40) (s : string) : string =
  let ws = strip_tags (to_html s) |> String.split_on_char ' ' |> List.filter (fun w -> String.trim w <> "") in
  let rec take k = function [] -> [] | _ when k = 0 -> [] | x :: xs -> x :: take (k - 1) xs in
  let picked = take words ws in
  String.concat " " picked ^ (if List.length ws > words then "…" else "")

(* ── the CLIENT renderer: Markdown → Fur vnodes (the editor's live preview) ───────────────────────────
   Fur has NO client-side raw-HTML injection (its XSS posture: a client-created [Fur.raw] degrades to inert
   text), so the reactive preview can't go through [to_html]. This renders the SAME subset to real Fur
   ELEMENTS — reactive, and XSS-safe by construction (all text flows through [Fur.text], which escapes; no
   attribute carries an unchecked url). It mirrors [to_html] block-for-block, so the preview matches the
   published article. Kept separate from [to_html] so the server/RSS path stays a pure string with no deps. *)
let inline_vnodes (s : string) : Fur.vnode list =
  let n = String.length s in
  let out = ref [] and buf = Buffer.create 16 in
  let flush () = if Buffer.length buf > 0 then (out := Fur.text (Buffer.contents buf) :: !out; Buffer.clear buf) in
  let emit v = flush (); out := v :: !out in
  let i = ref 0 in
  let find sub from =
    let sl = String.length sub in
    let rec go k = if k + sl > n then -1 else if String.sub s k sl = sub then k else go (k + 1) in
    go from
  in
  while !i < n do
    let c = s.[!i] in
    if c = '`' then (
      match find "`" (!i + 1) with
      | -1 -> Buffer.add_char buf '`'; incr i
      | j -> emit (Fur.h "code" [] [ Fur.text (String.sub s (!i + 1) (j - !i - 1)) ]); i := j + 1)
    else if c = '*' && !i + 1 < n && s.[!i + 1] = '*' then (
      match find "**" (!i + 2) with
      | -1 -> Buffer.add_string buf "**"; i := !i + 2
      | j -> emit (Fur.h "strong" [] [ Fur.text (String.sub s (!i + 2) (j - !i - 2)) ]); i := j + 2)
    else if c = '*' || c = '_' then (
      let d = String.make 1 c in
      match find d (!i + 1) with
      | -1 -> Buffer.add_char buf c; incr i
      | j -> emit (Fur.h "em" [] [ Fur.text (String.sub s (!i + 1) (j - !i - 1)) ]); i := j + 1)
    else if c = '[' then (
      match find "]" (!i + 1) with
      | rb when rb >= 0 && rb + 1 < n && s.[rb + 1] = '(' -> (
        match find ")" (rb + 2) with
        | -1 -> Buffer.add_char buf '['; incr i
        | rp ->
          let text = String.sub s (!i + 1) (rb - !i - 1) in
          let url = String.sub s (rb + 2) (rp - rb - 2) in
          if is_safe_url url then emit (Fur.h "a" [ Fur.attr "href" url ] [ Fur.text text ]) else emit (Fur.text text);
          i := rp + 1)
      | _ -> Buffer.add_char buf '['; incr i)
    else (Buffer.add_char buf c; incr i)
  done;
  flush ();
  List.rev !out

let to_vnode (src : string) : Fur.vnode =
  let lines = Array.of_list (String.split_on_char '\n' src) in
  let n = Array.length lines in
  let out = ref [] in
  let push v = out := v :: !out in
  let i = ref 0 in
  let cur () = String.trim lines.(!i) in
  let special l =
    let l = String.trim l in
    l = "" || starts_with l "```" || starts_with l "# " || starts_with l "## " || starts_with l "### "
    || starts_with l "- " || starts_with l "* " || starts_with l "> " || l = "---" || l = "***" || ol_item l <> None
  in
  while !i < n do
    let t = cur () in
    if t = "" then incr i
    else if starts_with t "```" then (
      incr i;
      let acc = Buffer.create 64 in
      while !i < n && String.trim lines.(!i) <> "```" do Buffer.add_string acc lines.(!i); Buffer.add_char acc '\n'; incr i done;
      if !i < n then incr i;
      push (Fur.h "pre" [] [ Fur.h "code" [] [ Fur.text (Buffer.contents acc) ] ]))
    else if t = "---" || t = "***" then (push (Fur.h "hr" [] []); incr i)
    else if starts_with t "### " then (push (Fur.h "h3" [] (inline_vnodes (String.sub t 4 (String.length t - 4)))); incr i)
    else if starts_with t "## " then (push (Fur.h "h2" [] (inline_vnodes (String.sub t 3 (String.length t - 3)))); incr i)
    else if starts_with t "# " then (push (Fur.h "h1" [] (inline_vnodes (String.sub t 2 (String.length t - 2)))); incr i)
    else if starts_with t "> " then (
      let acc = Buffer.create 64 in
      while !i < n && starts_with (cur ()) "> " do
        let l = cur () in Buffer.add_string acc (String.sub l 2 (String.length l - 2)); Buffer.add_char acc ' '; incr i
      done;
      push (Fur.h "blockquote" [] [ Fur.h "p" [] (inline_vnodes (String.trim (Buffer.contents acc))) ]))
    else if starts_with t "- " || starts_with t "* " then (
      let items = ref [] in
      while !i < n && (let l = cur () in starts_with l "- " || starts_with l "* ") do
        let l = cur () in items := Fur.h "li" [] (inline_vnodes (String.sub l 2 (String.length l - 2))) :: !items; incr i
      done;
      push (Fur.h "ul" [] (List.rev !items)))
    else if ol_item t <> None then (
      let items = ref [] in
      while !i < n && ol_item (cur ()) <> None do
        (match ol_item (cur ()) with Some it -> items := Fur.h "li" [] (inline_vnodes it) :: !items | None -> ());
        incr i
      done;
      push (Fur.h "ol" [] (List.rev !items)))
    else (
      let acc = Buffer.create 64 in
      while !i < n && not (special lines.(!i)) do Buffer.add_string acc (String.trim lines.(!i)); Buffer.add_char acc ' '; incr i done;
      push (Fur.h "p" [] (inline_vnodes (String.trim (Buffer.contents acc)))))
  done;
  Fur.frag (List.rev !out)

(* ── tests ──────────────────────────────────────────────────────────────────────────────────────── *)

let has hay needle =
  let n = String.length needle and m = String.length hay in
  let rec go i = i + n <= m && (String.sub hay i n = needle || go (i + 1)) in
  go 0

let%test "escape-by-default: raw HTML is inert, never a live tag" =
  let h = to_html "a <script>alert(1)</script> b" in
  (not (has h "<script>")) && has h "&lt;script&gt;"

let%test "headings + bold + italic + code render" =
  let h = to_html "# Title\n\nsome **bold** and *soft* and `x`" in
  has h "<h1>Title</h1>" && has h "<strong>bold</strong>" && has h "<em>soft</em>" && has h "<code>x</code>"

let%test "a bullet list becomes <ul><li>" =
  let h = to_html "- one\n- two" in
  has h "<ul>" && has h "<li>one</li>" && has h "<li>two</li>"

let%test "a safe link renders; a javascript: link is dropped to plain text" =
  let ok = to_html "[home](/) and [x](https://ex.com)" in
  let bad = to_html "[click](javascript:alert(1))" in
  has ok {|<a href="/">home</a>|} && has ok "https://ex.com"
  && (not (has bad "<a")) && has bad "click"

let%test "fenced code escapes its contents, no inline formatting" =
  let h = to_html "```\nlet x = a < b && *y*\n```" in
  has h "<pre><code>" && has h "&lt; b" && not (has h "<em>")

let%test "reading time is at least a minute; excerpt is tag-free" =
  reading_minutes "one two three" = 1
  && (let e = excerpt ~words:2 "# Hi\n\nhello **there** friend" in not (has e "<") && has e "Hi")

(* the client renderer produces REAL elements — SSR-rendering the vnode gives the same tags as to_html
   (so the live preview matches the shipped article), and text still escapes (no raw-HTML injection) *)
let%test "to_vnode renders the subset to real Fur elements, matching to_html's tags" =
  let h = Fur.to_html (to_vnode "# Title\n\nsome **bold** and *soft* and `x`\n\n- one\n- two") in
  has h "<h1>Title</h1>" && has h "<strong>bold</strong>" && has h "<em>soft</em>" && has h "<code>x</code>"
  && has h "<li>one</li>" && has h "<li>two</li>"

let%test "to_vnode escapes by default — a <script> is inert text, never a live element" =
  let h = Fur.to_html (to_vnode "a <script>alert(1)</script> b") in
  (not (has h "<script>")) && has h "&lt;script&gt;"
