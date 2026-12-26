(* See tty.mli. Terminal capability detection + the low-level escape-sequence helpers the UI
   builds on. All detection happens ONCE at startup; everything else is pure string-building. *)

type t = { color : bool; hyperlinks : bool; interactive : bool; width : unit -> int }

let getenv k = match Sys.getenv_opt k with Some v -> v | None -> ""
let present k = match Sys.getenv_opt k with Some v -> v <> "" | None -> false

external columns : Unix.file_descr -> int = "fennec_tty_columns" [@@noalloc]

(* COLUMNS, else what the terminal says, else 80 *)
let width () =
  match Option.bind (Sys.getenv_opt "COLUMNS") int_of_string_opt with
  | Some n when n > 0 -> n
  | _ -> ( match columns Unix.stdout with 0 -> 80 | n -> n)

(* OSC 8 hyperlink support, by terminal allow-list. Unknown terminals get a plain (still
   copy-pasteable) URL rather than risking escape soup — conservative on purpose. *)
let supports_hyperlinks () =
  if present "CI" then false
  else
    match getenv "TERM_PROGRAM" with
    | "iTerm.app" | "WezTerm" | "ghostty" | "vscode" | "Hyper" -> true
    | "Apple_Terminal" -> false (* Terminal.app has no OSC 8 *)
    | _ -> present "WT_SESSION" || present "KITTY_WINDOW_ID" || (match int_of_string_opt (getenv "VTE_VERSION") with Some v -> v >= 5000 | None -> false)

let detect () =
  let interactive = try Unix.isatty Unix.stdout with _ -> false in
  (* colour precedence (documented): NO_COLOR > FORCE_COLOR > is-a-tty *)
  let color = if present "NO_COLOR" then false else if present "FORCE_COLOR" then true else interactive in
  { color; hyperlinks = color && interactive && supports_hyperlinks (); interactive; width = (if interactive then width else Fun.const 80) }

let%fixture in_terminal variables f =
  let none = List.map (fun k -> (k, "")) [ "CI"; "WT_SESSION"; "KITTY_WINDOW_ID"; "VTE_VERSION"; "TERM_PROGRAM"; "NO_COLOR"; "FORCE_COLOR" ] in
  Hunt_unit.with_env (List.filter (fun (k, _) -> not (List.mem_assoc k variables)) none @ variables) f

let%test "NO_COLOR counts more than FORCE_COLOR, and that more than what is there" =
  in_terminal [ ("FORCE_COLOR", "1") ] (fun () -> (detect ()).color) && not (in_terminal [ ("FORCE_COLOR", "1"); ("NO_COLOR", "1") ] (fun () -> (detect ()).color))

let%test "which terminals know links" =
  let known variables = in_terminal variables supports_hyperlinks in
  known [ ("TERM_PROGRAM", "iTerm.app") ] && known [ ("WT_SESSION", "1") ]
  && (not (known [ ("TERM_PROGRAM", "Apple_Terminal") ])) && not (known [ ("TERM_PROGRAM", "iTerm.app"); ("CI", "true") ])

(* a plain capability set for non-interactive sinks (pipes, CI, tests) *)
let plain = { color = false; hyperlinks = false; interactive = false; width = Fun.const 80 }

(* ---- pure string builders ---- *)

let sgr t code s = if t.color then "\027[" ^ code ^ "m" ^ s ^ "\027[0m" else s

let%test "colours only where there are some" =
  sgr plain "32" "x" = "x" && sgr { plain with color = true } "32" "x" = "\027[32mx\027[0m"

(* OSC 8: ESC ] 8 ;; URI ST  text  ESC ] 8 ;; ST  — falls back to plain [text] when unsupported *)
let hyperlink t ~url ~text = if t.hyperlinks then Printf.sprintf "\027]8;;%s\027\\%s\027]8;;\027\\" url text else text

let%test "a link is its text where the terminal knows none" =
  hyperlink plain ~url:"http://x" ~text:"X" = "X" && hyperlink { plain with hyperlinks = true } ~url:"http://x" ~text:"X" = "\027]8;;http://x\027\\X\027]8;;\027\\"

(* live-region control (only meaningful when interactive; emitted as-is) *)
let cursor_up n = if n <= 0 then "" else Printf.sprintf "\027[%dA" n
let erase_below = "\027[J" (* erase from cursor to end of screen *)
let cr = "\r"

(* visible length: bytes minus ANSI SGR and OSC 8 sequences, and counting a UTF-8 codepoint as 1
   (good enough for our glyphs; not full grapheme width). Used to truncate to the terminal width. *)
let visible_width (s : string) : int =
  let n = String.length s and i = ref 0 and w = ref 0 in
  while !i < n do
    let c = s.[!i] in
    if c = '\027' then (
      (* skip CSI (ESC[ … letter) or OSC 8 (ESC] … ST) *)
      if !i + 1 < n && s.[!i + 1] = '[' then (
        i := !i + 2;
        while !i < n && not (s.[!i] >= '@' && s.[!i] <= '~') do incr i done;
        if !i < n then incr i)
      else if !i + 1 < n && s.[!i + 1] = ']' then (
        i := !i + 2;
        while !i < n && not (s.[!i] = '\007' || (s.[!i] = '\027' && !i + 1 < n && s.[!i + 1] = '\\')) do incr i done;
        if !i < n && s.[!i] = '\027' then i := !i + 2 else if !i < n then incr i)
      else incr i)
    else (
      (* count one per UTF-8 lead byte (skip continuation bytes 0x80..0xBF) *)
      if Char.code c < 0x80 || Char.code c >= 0xC0 then incr w;
      incr i)
  done;
  !w

let%test_unit "the width of a line: a column for each code point, and none for what colours it" =
  let is text width = Hunt_unit.check_eq ~show:string_of_int (String.escaped text) ~expected:width ~got:(visible_width text) in
  is "hello" 5;
  is "\027[32mhi\027[0m" 2;
  is "\027]8;;u\027\\link\027]8;;\027\\" 4;
  is "🦊x" 2;
  is "ab\027[" 2;
  is "ab\027]8;;u" 2;
  is "👩‍🚀" 3

let input ?(paint = Fun.id) t line ~cursor =
  let width = t.width () in
  let whole = visible_width line and before = visible_width (String.sub line 0 cursor) in
  (* a terminal stays in a row that is just full: one blank more, and it is in the next *)
  let drawn = paint (if whole > 0 && whole mod width = 0 then line ^ " " else line) in
  let row = before / width and right = before mod width in
  (drawn ^ cr ^ cursor_up ((whole / width) - row) ^ (if right > 0 then Printf.sprintf "\027[%dC" right else ""), row)

let%test_unit "what is typed: the cursor goes back to its place, also in a line of several rows" =
  let typed line cursor = input { plain with width = Fun.const 10 } line ~cursor and xs n = String.make n 'x' in
  Hunt_unit.check "in one row, where a glyph of two bytes is one column" (typed "\xc2\xbb ab" 4 = ("\xc2\xbb ab\r\027[3C", 0));
  Hunt_unit.check "in three rows, up to the one with the cursor" (typed (xs 25) 13 = (xs 25 ^ "\r\027[1A\027[3C", 1));
  Hunt_unit.check "behind a full row it is in the next one" (typed (xs 10) 10 = (xs 10 ^ " \r", 1))

(* a line wider than the terminal goes on in the next row *)
let rows t line = max 1 ((visible_width line + t.width () - 1) / t.width ())

let%test "a line takes as many rows as it needs, and an empty one is a row, too" =
  List.map (rows { plain with width = Fun.const 10 }) [ ""; "ten chars."; "eleven char"; "\027[31mten chars.\027[0m"; String.make 21 'x' ] = [ 1; 1; 2; 1; 3 ]
