(* See ui.mli. The dev terminal: a quiet, append-only event log of what happened, plus ONE live
   region pinned at the bottom that always reflects the current outstanding problems. The problem
   region is repainted in place (cursor-up + erase) so it stays current and clears when the build
   is FIXED — not when the next event scrolls it away. Under it, one line tells what is being done
   while something takes its time. On a non-interactive sink (pipe/CI) it degrades to plain append
   lines with the same information. The supervisor is the sole writer, so the region is never
   corrupted by interleaved server output. *)

module D = Diagnostics

type level = Info | Warn | Error

type t = {
  out : string -> unit;
  caps : Tty.t;
  began : float; (* when fennec was started: what the first start is measured from *)
  mutable ready_shown : bool;
  mutable problems : D.problem list; (* current outstanding ([] = healthy) *)
  mutable raw : string; (* unparseable diagnostic text, shown verbatim if [problems] is empty *)
  mutable serving : bool; (* is a last-good server still up while broken? *)
  mutable work : string; (* the line that tells what is being done; "" when nothing takes its time *)
  mutable looked : float; (* when that line was looked after last *)
  mutable drawn : string list; (* the live region as it stands on the screen (interactive only) *)
  mutable prompt : (string * int) option; (* the REPL input line + the cursor's byte in it, for `dev --console` *)
  mutable prompt_drawn : (string * int) option; (* the one that is on the screen, below everything *)
  mutable builds : int;
  mutable total_ms : float;
}

let stdout_writer s = print_string s; flush stdout
let now () = Unix.gettimeofday ()

let create ?(out = stdout_writer) ?caps () =
  let caps = match caps with Some c -> c | None -> Tty.detect () in
  { out; caps; began = now (); ready_shown = false; problems = []; raw = ""; serving = false; work = "";
    looked = 0.; drawn = []; prompt = None; prompt_drawn = None; builds = 0; total_ms = 0. }

let began t = t.began

(* ---- colour + glyph helpers ---- *)
let c t code s = Tty.sgr t.caps code s
let dim t s = c t "2" s
let green t s = c t "32" s
let cyan t s = c t "36" s
let yellow t s = c t "33" s
let red t s = c t "31" s

(* the trigger-label column width: event lines pad the trigger to this so the timing column lines
   up, and [fmt_trigger] trims the label to fit the terminal minus this gutter *)
let trigger_col = 28

(* trigger files → a short "first/path +N" label, with the long head trimmed from the left so the
   filename always survives *)
let fmt_trigger (caps : Tty.t) trig =
  let strip s = match Dune_watch.find_sub s " changed" with Some i -> String.sub s 0 i | None -> s in
  match trig with
  | [] -> "filesystem change"
  | first :: rest ->
    let head = strip first in
    let budget = max 16 (caps.width () - trigger_col) in
    let head = if String.length head > budget then "…" ^ String.sub head (String.length head - budget + 1) (budget - 1) else head in
    if rest = [] then head else Printf.sprintf "%s +%d" head (List.length rest)

let fmt_ms = function Some ms -> Printf.sprintf "%.0fms" ms | None -> "—"

(* how long a person has waited: "412ms", "1.9s", "12s", "1m 12s" *)
let fmt_seconds n = if n < 60 then Printf.sprintf "%ds" n else Printf.sprintf "%dm %02ds" (n / 60) (n mod 60)

let fmt_took seconds =
  if seconds < 1. then Printf.sprintf "%.0fms" (seconds *. 1000.)
  else if seconds < 10. then Printf.sprintf "%.1fs" seconds
  else fmt_seconds (int_of_float seconds)

let%test "how long it took, as a person says it" =
  List.map fmt_took [ 0.412; 1.94; 12.7; 72.; 605. ] = [ "412ms"; "1.9s"; "12s"; "1m 12s"; "10m 05s" ]

(* A code frame read from the source itself — for errors where dune gives no excerpt (mlx/ocaml
   SYNTAX errors). dune's line:col is a real byte offset, but it marks the parser's point of
   confusion (often past the actual typo), so we show a few lines of CONTEXT around it: the user
   sees the structure and can spot the real mistake even when the caret lands downstream. The
   error line is shown bright, its neighbours dim, with a red caret under dune's column. Returns
   pre-coloured lines; [] if the file/line can't be read. *)
let code_frame t ~file ~line ~col : string list =
  if line <= 0 then []
  else
    match (try Some (In_channel.with_open_text file In_channel.input_all) with _ -> None) with
    | None -> []
    | Some content ->
      let arr = Array.of_list (String.split_on_char '\n' content) in
      let n = Array.length arr in
      if line > n then []
      else begin
        (* favour lines BEFORE the marked line: a syntax error's real cause (an unterminated
           string, an unmatched open delimiter) is almost always above dune's confusion point, so
           more upward context makes it visible even when the caret lands downstream *)
        let lo = max 1 (line - 4) and hi = min n (line + 2) in
        let gutw = String.length (string_of_int hi) in
        let acc = ref [] in
        for ln = lo to hi do
          let src = arr.(ln - 1) in
          let g = Printf.sprintf "%*d | " gutw ln in
          if ln = line then begin
            acc := (g ^ src) :: !acc;
            if col > 0 then begin
              (* indent by the DISPLAY width of the prefix (so multibyte before the caret aligns) *)
              let prefix = String.sub src 0 (min (String.length src) (col - 1)) in
              acc := (String.make (String.length g + Tty.visible_width prefix) ' ' ^ red t "^") :: !acc
            end
          end
          else acc := dim t (g ^ src) :: !acc
        done;
        List.rev !acc
      end

(* a place and what is wrong there. dune's own excerpt when it gave one (type errors: it underlines the exact span), and otherwise
   the lines of the source around it (a syntax error has none) *)
let problem_lines t (p : D.problem) =
  let loc = if p.col > 0 then Printf.sprintf "%s:%d:%d" p.file p.line p.col else Printf.sprintf "%s:%d" p.file p.line in
  let frame = if p.excerpt <> [] then List.map (dim t) p.excerpt else code_frame t ~file:p.file ~line:p.line ~col:p.col in
  let message = if p.message = "" then [] else String.split_on_char '\n' p.message in
  (cyan t loc :: frame) @ message @ List.map (dim t) p.related

let render_region t : string =
  if t.problems = [] && t.raw = "" then ""
  else begin
    let b = Buffer.create 256 in
    let errors, warnings = D.count t.problems in
    let head =
      let parts = (if errors > 0 then [ Printf.sprintf "%d error%s" errors (if errors = 1 then "" else "s") ] else [])
        @ (if warnings > 0 then [ Printf.sprintf "%d warning%s" warnings (if warnings = 1 then "" else "s") ] else []) in
      let summary = if parts = [] then "build failed" else "build failed · " ^ String.concat " · " parts in
      (* make the server state explicit: a last-good server still answers, OR (a failed first
         build) there is NO server yet — so the dev URL / livereload won't connect until it's fixed *)
      summary ^ dim t (if t.serving then " · last good build still serving" else " · server not running")
    in
    Buffer.add_string b (Printf.sprintf "  %s %s\n" (red t "✗") head);
    if t.problems = [] then (
      (* parser didn't recognise the format: show the raw text, dimmed, indented *)
      List.iter (fun l -> if String.trim l <> "" then Buffer.add_string b (Printf.sprintf "     %s\n" (dim t l))) (String.split_on_char '\n' t.raw))
    else
      List.iter
        (fun (p : D.problem) ->
          Buffer.add_char b '\n';
          List.iter (fun l -> Buffer.add_string b (Printf.sprintf "     %s\n" l)) (problem_lines t p))
        t.problems;
    Buffer.contents b
  end

(* ---- live-region plumbing ---- *)

(* The live "tail" of an interactive terminal: the problems, the line about what is being done and, under [dev --console],
   the REPL prompt. What stands there is taken away, [above] goes into the log, and the tail as it is now is drawn under it;
   all in one piece, so that nothing flickers. A line wider than the terminal takes several rows, and how many can change
   with the window. The cursor stands below the tail, or in the prompt, which is drawn last. *)
let redraw ?(above = "") t =
  let typed = Option.map (fun (line, cursor) -> Tty.input t.caps line ~cursor) in
  let rows = List.fold_left (fun n line -> n + Tty.rows t.caps line) (Option.fold ~none:0 ~some:snd (typed t.prompt_drawn)) t.drawn in
  let erase = if t.drawn = [] && t.prompt_drawn = None then "" else Tty.cr ^ Tty.cursor_up rows ^ Tty.erase_below in
  let tail = render_region t ^ if t.work = "" then "" else t.work ^ "\n" in
  let prompt = Option.fold ~none:"" ~some:fst (typed t.prompt) in
  t.drawn <- (if tail = "" then [] else String.split_on_char '\n' (String.sub tail 0 (String.length tail - 1)));
  t.prompt_drawn <- t.prompt;
  t.out (erase ^ above ^ tail ^ prompt)

(* print for good, keeping the live tail pinned below *)
let print t text = if t.caps.interactive then redraw ~above:text t else t.out text
let log t line = print t (line ^ "\n")

(* ── dev --console: the REPL prompt as the bottom anchor (interactive only) ──────────────────────── *)

(* (re)draw the input line; everything else (HTTP, build, problems) streams ABOVE it via [log]. *)
let set_prompt t line ~cursor =
  if t.caps.interactive then (t.prompt <- Some (line, cursor); redraw t)

(* freeze the current input line into the scrollback (on submit), then drop it; the caller redraws the
   fresh empty prompt next *)
let commit_prompt t =
  match t.prompt with
  | Some (line, _) when t.caps.interactive -> t.prompt <- None; redraw ~above:(line ^ "\n") t
  | _ -> ()

(* ---- what is being done ---- *)

type work = { what : string; since : float; steps : unit -> Dune_progress.steps option }

let work_line t { what; since; steps } =
  let seconds = int_of_float (now () -. since) in
  let long = if seconds < 1 then [] else [ fmt_seconds seconds ] in
  let far = match steps () with Some { finished; known } -> [ Printf.sprintf "%d of %d steps" finished known ] | None -> [] in
  "  " ^ String.concat (dim t " · ") ((dim t "· " ^ what) :: List.map (dim t) (long @ far))

let working t work =
  if t.caps.interactive then
    match work with
    | None -> if t.work <> "" then (t.work <- ""; redraw t)
    | Some work ->
      (* four times a second is as good as always, and asks no more of dune than that *)
      if t.work = "" || now () -. t.looked >= 0.25 then begin
        t.looked <- now ();
        let line = work_line t work in
        if line <> t.work then (t.work <- line; redraw t)
      end

let meanwhile t what =
  let show () = working t (Some { what; since = t.began; steps = Fun.const None }) in
  show ();
  Command.while_waiting show

let during what f =
  let t = create () in
  meanwhile t what;
  Fun.protect ~finally:(fun () -> Command.while_waiting ignore; working t None) f

(* ---- event lines ---- *)
let event t glyph color trigger ms verb =
  t.builds <- t.builds + 1;
  (match ms with Some m -> t.total_ms <- t.total_ms +. m | None -> ());
  let g = color t glyph in
  let trg = fmt_trigger t.caps trigger in
  (* pad trigger so the timing column lines up *)
  let pad = max 0 (trigger_col - Tty.visible_width trg) in
  let line = Printf.sprintf "  %s  %s%s  %s  %s" g trg (String.make pad ' ') (dim t (Printf.sprintf "%6s" (fmt_ms ms))) (dim t verb) in
  log t line

let healthy t = t.problems <- []; t.raw <- ""

let rebuilt t ~trigger ~ms = healthy t; event t "●" green trigger ms "reload"
let reloaded t ~trigger ~ms = healthy t; event t "↻" cyan trigger ms "reload"
let restyled t ~trigger ~ms = healthy t; event t "↻" cyan trigger ms "css"

let tested t ~passed ~failed ~libs ~ms =
  let ms_opt = if ms > 0.0 then Some ms else None in
  if failed = 0 then
    log t (Printf.sprintf "  %s  tests %s  %s  %s"
      (green t "✓")
      (green t (string_of_int passed))
      (dim t (Printf.sprintf "%6s" (fmt_ms ms_opt)))
      (dim t (Printf.sprintf "%d lib%s" libs (if libs = 1 then "" else "s"))))
  else
    log t (Printf.sprintf "  %s  tests %s  %s  %s"
      (red t "✗")
      (red t (Printf.sprintf "%d passed, %d failed" passed failed))
      (dim t (Printf.sprintf "%6s" (fmt_ms ms_opt)))
      (dim t (Printf.sprintf "%d lib%s" libs (if libs = 1 then "" else "s"))))

let failed t ~raw ~trigger:_ ~serving =
  t.problems <- D.parse raw;
  t.raw <- (if t.problems = [] then String.trim raw else "");
  t.serving <- serving;
  if t.caps.interactive then redraw t else t.out (render_region t)

let%fixture contains_ hay needle =
  let lh = String.length hay and ln = String.length needle in
  let rec go i = i + ln <= lh && (String.sub hay i ln = needle || go (i + 1)) in
  ln = 0 || go 0

let%fixture sample_ =
  "File \"index.mlx\", line 11, characters 8-16:\n11 |     <h1>{greeting}</h1>\n         ^^^^^^^^\nError: Unbound value greeting\n"

let%test_unit "interactive — live region" =
  let chk = Hunt_unit.check in
  let ibuf = Buffer.create 512 in
  let iout s = Buffer.add_string ibuf s in
  let itake () = let s = Buffer.contents ibuf in Buffer.clear ibuf; s in
  let icaps = { Tty.plain with interactive = true } in
  let iui = create ~out:iout ~caps:icaps () in
  failed iui ~raw:sample_ ~trigger:[] ~serving:false;
  ignore (itake ());
  rebuilt iui ~trigger:[ "index.mlx changed" ] ~ms:(Some 40.);
  let s = itake () in
  chk "fixing erases the region (cursor-up + erase-below)" (contains_ s "\027[" && contains_ s "\027[J");
  chk "fixing then shows the success line" (contains_ s "reload")

(* a green build that changed nothing the server cares about (e.g. reverting a typo to a
   byte-identical artifact): if a problem panel was up, it's now FIXED — drop it and confirm, so
   the panel can never get stuck showing a stale error. Silent if there was nothing to clear. *)
let resolved t ~ms =
  if t.problems <> [] || t.raw <> "" then begin
    t.problems <- [];
    t.raw <- "";
    let pad = String.make (max 0 (trigger_col - 8)) ' ' (* "resolved" is 8 cols *) in
    log t (Printf.sprintf "  %s  resolved%s  %s" (green t "●") pad (dim t (Printf.sprintf "%6s" (fmt_ms ms))))
  end

let%test_unit "plain mode — code frame" =
  let chk = Hunt_unit.check in
  let buf = Buffer.create 512 in
  let out s = Buffer.add_string buf s in
  let take () = let s = Buffer.contents buf in Buffer.clear buf; s in
  let ui = create ~out ~caps:Tty.plain () in
  let tmp = Filename.temp_file "fennec_cf" ".ml" in
  (let oc = open_out tmp in output_string oc "let a = 1\nlet b = (\nlet c = 3\nlet d = 4\n"; close_out oc);
  failed ui ~raw:(Printf.sprintf "File %S, line 2, characters 8-9:\nError: Syntax error\n" tmp) ~trigger:[] ~serving:false;
  let s = take () in
  chk "code frame shows the error line read from source" (contains_ s "let b = (");
  chk "code frame includes a line of context" (contains_ s "let a = 1");
  chk "code frame draws a caret" (contains_ s "^");
  resolved ui ~ms:None;
  (try Sys.remove tmp with _ -> ());
  failed ui ~raw:sample_ ~trigger:[] ~serving:false;
  chk "with no server the panel says 'server not running'" (contains_ (take ()) "server not running");
  resolved ui ~ms:None

(* ---- one-off notices ---- *)
(* it is said once and stays above what comes: the build is good *)
let warned t problems =
  List.iter
    (fun p -> match problem_lines t p with
      | place :: rest -> log t (String.concat "\n     " (Printf.sprintf "  %s %s" (yellow t "⚠") place :: rest))
      | [] -> ())
    problems

let%test "a warning of a good build is said with its place, and is no problem that stays" =
  let said = Buffer.create 64 in
  let ui = create ~out:(Buffer.add_string said) ~caps:Tty.plain () in
  warned ui (D.parse "File \"none.ml\", line 1, characters 4-9:\nWarning 22 [preprocessor]: nobody looks at ~id\n");
  Buffer.contents said = "  ⚠ none.ml:1:5\n     Warning 22 [preprocessor]: nobody looks at ~id\n" && render_region ui = ""

let notice t level msg =
  let g = match level with Info -> dim t "·" | Warn -> yellow t "⚠" | Error -> red t "✗" in
  log t (Printf.sprintf "  %s %s" g msg)

(* a terminal of [width] columns: what is on its screen after everything written to it *)
let%fixture screen ~width text =
  let rows = Hashtbl.create 16 and row = ref 0 and column = ref 0 in
  let get r = Option.value (Hashtbl.find_opt rows r) ~default:"" in
  let rec go = function
    | [] -> ()
    | "\n" :: rest -> incr row; column := 0; go rest
    | "\r" :: rest -> column := 0; go rest
    | "\027" :: "[" :: "J" :: rest -> Hashtbl.filter_map_inplace (fun r line -> if r >= !row then None else Some line) rows; go rest
    | "\027" :: "[" :: rest ->
      let rec number n = function d :: rest when d >= "0" && d <= "9" -> number ((10 * n) + int_of_string d) rest | rest -> (n, rest) in
      (match number 0 rest with
       | n, "A" :: rest -> row := max 0 (!row - n); go rest
       | n, "C" :: rest -> column := !column + n; go rest
       | _ -> failwith "an escape this terminal does not know")
    | glyph :: rest ->
      if !column = width then (incr row; column := 0);
      Hashtbl.replace rows !row (get !row ^ glyph);
      incr column;
      go rest
  in
  let rec glyphs i = if i >= String.length text then [] else
      let n = Uchar.utf_decode_length (String.get_utf_8_uchar text i) in String.sub text i n :: glyphs (i + n) in
  go (glyphs 0);
  List.init (1 + Hashtbl.fold (fun r _ last -> max r last) rows (-1)) get

let%test_unit "interactive — what is being done stands in one line, which goes without a trace" =
  let chk = Hunt_unit.check in
  let written = Buffer.create 512 in
  let ui = create ~out:(Buffer.add_string written) ~caps:{ Tty.plain with interactive = true; width = Fun.const 30 } () in
  let shown () = screen ~width:30 (Buffer.contents written) in
  let doing ?(since = now ()) ?(steps = Fun.const None) what = ui.looked <- 0.; working ui (Some { what; since; steps }) in
  doing "building";
  chk "at once, without a time that says nothing" (shown () = [ "  · building" ]);
  doing ~since:(now () -. 72.5) ~steps:(fun () -> Some { Dune_progress.finished = 164; known = 1612 }) "building";
  chk "how long, how far; wider than the terminal" (shown () = [ "  · building · 1m 12s · 164 of"; " 1612 steps" ]);
  let before = Buffer.length written in
  ui.looked <- 0.;
  working ui (Some { what = "building"; since = now () -. 72.5; steps = (fun () -> Some { finished = 164; known = 1612 }) });
  chk "nothing is written while it reads the same" (Buffer.length written = before);
  notice ui Info "a word";
  chk "what is printed goes above it" (shown () = [ "  · a word"; "  · building · 1m 12s · 164 of"; " 1612 steps" ]);
  working ui None;
  chk "and nothing is left of it" (shown () = [ "  · a word" ]);
  let piped = Buffer.create 16 in
  working (create ~out:(Buffer.add_string piped) ~caps:Tty.plain ()) (Some { what = "building"; since = 0.; steps = Fun.const None });
  chk "a pipe hears nothing of it" (Buffer.length piped = 0)

let app t line = log t line (* relay a server line verbatim, above the region *)

let%test "a prompt over two rows goes from both before a line is printed above it" =
  let b = Buffer.create 128 in
  let t = create ~out:(Buffer.add_string b) ~caps:{ Tty.plain with interactive = true; width = Fun.const 10 } () in
  set_prompt t "0123456789abc" ~cursor:13;
  Buffer.clear b;
  app t "said";
  Buffer.contents b = "\r\027[1A\027[Jsaid\n0123456789abc\r\027[3C"

(* ---- live HTTP traffic ---- *)

(* status-class colour, mirroring the event glyphs: 2xx green · 3xx cyan · 4xx yellow · 5xx red *)
let status_paint t code = if code >= 500 then red t else if code >= 400 then yellow t else if code >= 300 then cyan t else green t

(* a duration in the smallest unit that stays readable: µs under 1ms, ms under 1s, else s *)
let fmt_dur_us us =
  if us < 1000 then Printf.sprintf "%dµs" us
  else if us < 1_000_000 then Printf.sprintf "%.1fms" (float_of_int us /. 1000.)
  else Printf.sprintf "%.2fs" (float_of_int us /. 1_000_000.)

let fmt_bytes n =
  if n < 1024 then Printf.sprintf "%dB" n
  else if n < 1024 * 1024 then Printf.sprintf "%.1fKB" (float_of_int n /. 1024.)
  else Printf.sprintf "%.1fMB" (float_of_int n /. 1024. /. 1024.)

(* one finished request. The user chose "all requests, dim + colored": ambient traffic is dim with the
   status code carrying the colour, shown only in the interactive human view (it's pure noise piped to
   an agent). An error — the funnel set [error], OR any 5xx — is promoted to a prominent red line plus
   the message, and shown in BOTH modes so a piped agent sees runtime failures too. Always an
   append-only log line, never the live problem region (that's reserved for the build verdict). *)
let http t (a : Paw.Access.t) =
  let dur = fmt_dur_us a.dur_us and size = fmt_bytes a.bytes in
  if Paw.Access.is_error a then begin
    log t (Printf.sprintf "  %s  %s  %s %s   %s  %s" (red t "✗") (red t (Printf.sprintf "%3d" a.status)) a.meth a.path (dim t dur) (dim t size));
    match a.error with Some msg when msg <> "" -> log t (Printf.sprintf "        %s" (red t msg)) | _ -> ()
  end else if t.caps.interactive then
    log t (Printf.sprintf "  %s  %s  %s   %s  %s"
      (status_paint t a.status (Printf.sprintf "%3d" a.status))
      (dim t (Printf.sprintf "%-6s" a.meth)) (dim t a.path) (dim t dur) (dim t size))

let%fixture access_sample : Paw.Access.t =
  { ts = 0.; meth = "GET"; path = "/health"; status = 200; dur_us = 1234; bytes = 17; ip = None;
    req_id = None; error = None; version = "HTTP/1.1"; host = ""; referer = None; user_agent = None }

(* render [a] through a captured-output Ui at the given caps; return exactly what was printed *)
let%fixture render_http ~interactive a =
  let b = Buffer.create 128 in
  let t = create ~out:(Buffer.add_string b) ~caps:{ Tty.plain with interactive } () in
  http t a;
  Buffer.contents b

let%test "ambient traffic is suppressed when piped (pure noise for an agent)" =
  render_http ~interactive:false access_sample = ""

let%fixture has s sub = Dune_watch.find_sub s sub <> None

let%test "ambient 2xx renders interactively (status · verb · path · ms)" =
  let s = render_http ~interactive:true access_sample in
  has s "200" && has s "GET" && has s "/health" && has s "1.2ms"

let%test "a 5xx is promoted and shown EVEN when piped" =
  let a = { access_sample with status = 503; meth = "POST"; path = "/api" } in
  let s = render_http ~interactive:false a in
  has s "✗" && has s "503" && has s "POST" && has s "/api"

let%test "a funnel error message gets its own indented line" =
  let a = { access_sample with status = 500; error = Some "TLS handshake failed" } in
  has (render_http ~interactive:false a) "TLS handshake failed"

let%test "a sub-millisecond request reports microseconds" =
  has (render_http ~interactive:true { access_sample with dur_us = 850 }) "850µs"

let%test "a 4xx is ambient (interactive-only), never promoted" =
  let a = { access_sample with status = 404 } in
  render_http ~interactive:false a = "" && has (render_http ~interactive:true a) "404"

(* ---- lifecycle bookends ---- *)
let start t = t.out (Printf.sprintf "\n  %s %s\n\n" "🦊" "fennec dev")

let ready t ~urls ~gateway ~backend ~dir =
  if not t.ready_shown then begin
    t.ready_shown <- true;
    let block = Buffer.create 128 in
    List.iter (fun (name, url) -> Buffer.add_string block (Printf.sprintf "  %s  %s %s %s\n" (cyan t "➜") name (dim t "→") (Tty.hyperlink t.caps ~url ~text:url))) urls;
    (* the host-routed gateway: prod-identical selection — reach any domain here via its Host header
       (or an /etc/hosts entry). Dim, because the per-endpoint URLs above are the everyday targets. *)
    Buffer.add_string block (Printf.sprintf "     %s %s\n" (dim t "host routing →") (Tty.hyperlink t.caps ~url:gateway ~text:(dim t gateway)));
    (* the resolved data backend (from MONGO_URL), in the same cascade — :memory:, the embedded engine
       and its mongosh URL, or a real server *)
    (match backend with Some b -> Buffer.add_string block (Printf.sprintf "     %s %s\n" (dim t "data →") (dim t b)) | None -> ());
    Buffer.add_string block (Printf.sprintf "     %s\n" (dim t (Printf.sprintf "ready in %s · watching %s" (fmt_took (now () -. t.began)) dir)));
    t.work <- "";
    print t (Buffer.contents block)
  end

let%test_unit "plain mode — content" =
  let chk = Hunt_unit.check in
  let buf = Buffer.create 512 in
  let out s = Buffer.add_string buf s in
  let take () = let s = Buffer.contents buf in Buffer.clear buf; s in
  let ui = create ~out ~caps:Tty.plain () in
  start ui;
  chk "banner shows the fox + name" (contains_ (take ()) "fennec dev");
  ready ui ~urls:[ ("web", "http://localhost:4001") ] ~gateway:"http://localhost:4000"
    ~backend:(Some "embedded · mongosh mongodb://localhost:27017") ~dir:"examples/site";
  let s = take () in
  chk "ready shows the endpoint URL" (contains_ s "http://localhost:4001");
  chk "ready shows the endpoint name" (contains_ s "web");
  chk "ready shows the gateway URL" (contains_ s "http://localhost:4000");
  chk "ready shows the host-routing label" (contains_ s "host routing");
  chk "ready shows the data backend" (contains_ s "mongosh mongodb://localhost:27017");
  chk "ready shows the time" (contains_ s "ready in " && contains_ s "ms · ");
  chk "ready shows the watched dir" (contains_ s "watching examples/site");
  ready ui ~urls:[ ("web", "http://localhost:4001") ] ~gateway:"http://localhost:4000" ~backend:None ~dir:"examples/site";
  chk "ready is idempotent (a second report prints nothing)" (take () = "");
  rebuilt ui ~trigger:[ "index.mlx changed" ] ~ms:(Some 38.);
  let s = take () in
  chk "rebuilt shows file, ms, effect" (contains_ s "index.mlx" && contains_ s "38ms" && contains_ s "reload");
  restyled ui ~trigger:[ "main.scss changed" ] ~ms:(Some 9.);
  chk "restyled is labelled css" (contains_ (take ()) "css");
  failed ui ~raw:sample_ ~trigger:[] ~serving:true;
  let s = take () in
  chk "failed shows the error count" (contains_ s "1 error");
  chk "failed notes the last good server" (contains_ s "last good build still serving");
  chk "failed shows the location" (contains_ s "index.mlx:11");
  chk "failed shows the message" (contains_ s "Unbound value greeting");
  resolved ui ~ms:(Some 12.);
  chk "resolved clears the panel with a confirmation line" (contains_ (take ()) "resolved");
  resolved ui ~ms:(Some 5.);
  chk "resolved is silent when nothing is outstanding" (take () = "")

let stopped t =
  t.work <- "";
  t.prompt <- None;
  if t.caps.interactive then redraw t;
  let avg = if t.builds > 0 then t.total_ms /. float_of_int t.builds else 0. in
  let tail = if t.builds > 0 then Printf.sprintf " — %d build%s, %.0fms avg" t.builds (if t.builds = 1 then "" else "s") avg else "" in
  t.out (Printf.sprintf "\n  %s%s\n" (dim t "stopped") (dim t tail))
