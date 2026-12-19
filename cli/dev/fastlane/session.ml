(* See session.mli. What ONE editing session has heard, and what it is told next — so several agents
   on one dev server each get feedback about their own work, as a delta:

   - its findings (introduced by its edits, or by an edit nobody claimed) — the NEW ones in full, the
     ones it already heard as one line, the ones that went away as "fixed";
   - other sessions' findings as one line ("not yours"), never their full text.

   State lives in [<journal dir>/sessions/<session>.heard] (the keys it was last told) and
   [.blocked] (the verdict its stop was last blocked at). Each hook process is short-lived; these
   files are the session's memory. A payload without a session id is the anonymous session "_",
   which owns everything — the single-agent behaviour. *)

let anonymous = "_"
let dir_of ~dir = Filename.concat dir "sessions"
let path ~dir session ext = Filename.concat (dir_of ~dir) (session ^ "." ^ ext)

let read path = try Some (In_channel.with_open_bin path In_channel.input_all) with Sys_error _ -> None

let write path s =
  (try Unix.mkdir (Filename.dirname path) 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ());
  Out_channel.with_open_bin path (fun oc -> output_string oc s)

let lines s = String.split_on_char '\n' s |> List.filter (fun l -> l <> "")
let heard ~dir session = Option.fold ~none:[] ~some:lines (read (path ~dir session "heard"))
let set_heard ~dir session keys = write (path ~dir session "heard") (String.concat "\n" keys ^ "\n")

let mine session (f : Finding.t) = session = anonymous || f.by = [] || List.mem session f.by

let first_line s = match lines s with l :: _ -> l | [] -> ""
let plural n word = Printf.sprintf "%d %s%s" n word (if n = 1 then "" else "s")

(* the verdict's head: its summary up to the first-diagnostic block, without the per-test failure
   lines (the findings below carry those, attributed) *)
let head summary =
  let rec take = function [] -> [] | "" :: _ -> [] | l :: rest -> l :: take rest in
  String.split_on_char '\n' summary |> take
  |> List.filter (fun l -> let l = String.trim l in not (String.starts_with ~prefix:"✗ " l || String.starts_with ~prefix:"FAIL " l))
  |> String.concat "\n"

let answer ~dir ~session ~summary ~(findings : Finding.t list) =
  let session = Option.value session ~default:anonymous in
  let before = heard ~dir session in
  if findings = [] && before = [] then summary
  else begin
    let yours, others = List.partition (mine session) findings in
    let current = List.map (fun (f : Finding.t) -> f.key) findings in
    let fresh = List.filter (fun (f : Finding.t) -> not (List.mem f.key before)) yours in
    let still = List.filter (fun (f : Finding.t) -> List.mem f.key before) yours in
    let fixed = List.filter (fun k -> not (List.mem k current)) before in
    let shown = List.filteri (fun i _ -> i < 3) fresh in
    let blocks =
      List.map (fun (f : Finding.t) -> f.text) shown
      @ (if List.length fresh > 3 then [ Printf.sprintf "+%d more new" (List.length fresh - 3) ] else [])
      @ (match still with
        | [] -> []
        | f :: _ -> [ Printf.sprintf "still failing, reported before: %d · %s" (List.length still) (first_line f.text) ])
      @ (if fixed = [] then [] else [ Printf.sprintf "fixed since your last verdict: %d" (List.length fixed) ])
      @ (match others with
        | [] -> []
        | _ ->
          let files = List.sort_uniq String.compare (List.filter_map (fun (f : Finding.t) -> if f.file = "" then None else Some f.file) others) in
          [ Printf.sprintf "not yours (another session's edits): %s%s" (plural (List.length others) "problem")
              (match files with [] -> "" | fs -> " in " ^ String.concat ", " (List.filteri (fun i _ -> i < 3) fs)) ])
    in
    set_heard ~dir session (List.map (fun (f : Finding.t) -> f.key) yours);
    String.concat "\n" ((head summary :: (if blocks = [] then [] else "" :: blocks)))
  end

let gate ~dir ~session ~event_id ~(findings : Finding.t list) =
  (* only what THIS session's edits introduced holds its stop — never an unclaimed or another's *)
  let owned = List.filter (fun (f : Finding.t) -> List.mem session f.by) findings in
  let blocked = path ~dir session "blocked" in
  if owned = [] || Option.map String.trim (read blocked) = Some (string_of_int event_id) then None
  else begin
    write blocked (string_of_int event_id);
    Some
      (Printf.sprintf "Fennec dev: your edits left %s unresolved:\n%s\nFix %s before finishing (or say why %s must stay)."
         (plural (List.length owned) "problem")
         (String.concat "\n" (List.map (fun (f : Finding.t) -> f.text) (List.filteri (fun i _ -> i < 5) owned)))
         (if List.length owned = 1 then "it" else "them") (if List.length owned = 1 then "it" else "they"))
  end

(* ──── tests ──── *)

let with_dir f =
  let d = Filename.concat (Filename.get_temp_dir_name ()) (Printf.sprintf "fennec-session-%d-%d" (Unix.getpid ()) (Random.bits ())) in
  Unix.mkdir d 0o755;
  Fun.protect ~finally:(fun () -> Dirs.remove_tree d) (fun () -> f d)

let f ?(by = []) file msg = { (Finding.of_diagnostic ~file ~message:msg ~text:(file ^ ": " ^ msg)) with by }
let has = Fennec_hunt_unit.str_contains
let failed = "build failed · a.ml · last good build still serving\n\na.ml:1\nE1"

let%test "first verdict: my new error in full, another session's as one line" =
  with_dir @@ fun dir ->
  let out = answer ~dir ~session:(Some "A") ~summary:failed ~findings:[ f ~by:[ "A" ] "a.ml" "E1"; f ~by:[ "B" ] "b.ml" "E2" ] in
  has out "build failed" && has out "a.ml: E1" && has out "not yours (another session's edits): 1 problem in b.ml"
  && not (has out "b.ml: E2")

let%test "the same error again is one line, not the full text; a fix is counted" =
  with_dir @@ fun dir ->
  ignore (answer ~dir ~session:(Some "A") ~summary:failed ~findings:[ f ~by:[ "A" ] "a.ml" "E1"; f ~by:[ "A" ] "c.ml" "E3" ]);
  let out = answer ~dir ~session:(Some "A") ~summary:failed ~findings:[ f ~by:[ "A" ] "a.ml" "E1" ] in
  has out "still failing, reported before: 1 · a.ml: E1" && has out "fixed since your last verdict: 1"

let%test "a clean verdict after errors says they are fixed, then goes quiet" =
  with_dir @@ fun dir ->
  ignore (answer ~dir ~session:(Some "A") ~summary:failed ~findings:[ f ~by:[ "A" ] "a.ml" "E1" ]);
  let out = answer ~dir ~session:(Some "A") ~summary:"a.ml · reload" ~findings:[] in
  out = "a.ml · reload\n\nfixed since your last verdict: 1"
  && answer ~dir ~session:(Some "A") ~summary:"a.ml · reload" ~findings:[] = "a.ml · reload"

let%test "no session id: the anonymous session owns everything (single-agent behaviour)" =
  with_dir @@ fun dir ->
  has (answer ~dir ~session:None ~summary:failed ~findings:[ f ~by:[ "B" ] "b.ml" "E2" ]) "b.ml: E2"

let%test "an unclaimed error (a human's edit) is everyone's" =
  with_dir @@ fun dir -> has (answer ~dir ~session:(Some "A") ~summary:failed ~findings:[ f "h.ml" "E" ]) "h.ml: E"

let%test "the stop gate blocks once per verdict, only for what this session broke" =
  with_dir @@ fun dir ->
  let fs = [ f ~by:[ "A" ] "a.ml" "E1"; f ~by:[ "B" ] "b.ml" "E2"; f "h.ml" "E3" ] in
  (match gate ~dir ~session:"A" ~event_id:7 ~findings:fs with
   | Some r -> has r "1 problem" && has r "a.ml: E1" && not (has r "b.ml") && not (has r "h.ml")
   | None -> false)
  && gate ~dir ~session:"A" ~event_id:7 ~findings:fs = None
  && gate ~dir ~session:"A" ~event_id:8 ~findings:fs <> None
  && gate ~dir ~session:"C" ~event_id:8 ~findings:fs = None
