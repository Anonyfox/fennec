type request =
  | Began of { session : string; call : string; files : string list }
  | Ended of { session : string; call : string; files : string list }
  | Leaves of { session : string }
  | Settled

type finding = { it : Finding.t; causes : Windows.change list }
type verdict = { number : int; summary : string; changes : Windows.change list }

type session = {
  mutable last : int; (* the verdict up to which it has heard *)
  mutable heard : string list; (* the problems that it knows of, by their keys *)
  mutable kept_at : int; (* the verdict for which its turn was not let go *)
  mutable errors : int;
  mutable knows : bool; (* what it is about *)
}

type 'a t = {
  about : string;
  windows : Windows.t;
  sessions : (string, session) Hashtbl.t;
  mutable undecided : Windows.change list;
  mutable findings : finding list; (* as things are *)
  mutable verdicts : verdict list; (* the last one first *)
  mutable number : int;
  mutable waiting : (request * 'a) list; (* the last one first *)
}

let anonymous = "_"
(* Until the first verdict the whole app is being built, for minutes maybe, and a save is in that. *)
let is_beginning t = t.number = 0

let create ~about = { about; windows = Windows.create (); sessions = Hashtbl.create 8; undecided = []; findings = []; verdicts = []; number = 0; waiting = [] }

let session t name =
  match Hashtbl.find_opt t.sessions name with
  | Some session -> session
  | None -> let session = { last = 0; heard = []; kept_at = 0; errors = 0; knows = false } in Hashtbl.replace t.sessions name session; session

let saved t files = t.undecided <- List.map (Windows.saved t.windows) files @ t.undecided
let made name change = name = anonymous || List.mem name (Windows.by change)

(* whoever asks after so many has not asked for a long time *)
let kept = 200

let told t ~summary ~tests ~reads findings =
  let changes = t.undecided in
  let of_files files = List.filter (fun change -> List.mem (Windows.file change) files) changes in
  let first_of lists = Option.value (List.find_opt (( <> ) []) lists) ~default:changes in
  let one (it : Finding.t) =
    match List.find_opt (fun known -> known.it.key = it.key) t.findings with
    | Some known -> { known with it }
    | None -> { it; causes = first_of [ of_files [ it.file ]; of_files (reads it.file) ] }
  in
  let still_fails known = Finding.is_test known.it && of_files [ known.it.file ] = [] && not (List.exists (fun (it : Finding.t) -> it.key = known.it.key) findings) in
  t.findings <- List.map one findings @ (if tests then [] else List.filter still_fails t.findings);
  t.undecided <- [];
  t.number <- t.number + 1;
  t.verdicts <- { number = t.number; summary; changes } :: List.filteri (fun i _ -> i < kept) t.verdicts

let ask t ~now request who =
  (match request with
   | Began { session; call; files } -> Windows.began t.windows ~now ~session ~call files
   | Ended { session; call; files } -> Windows.ended t.windows ~session ~call files
   | Leaves { session } -> Windows.leaves t.windows ~session
   | Settled -> ());
  match request with Began _ -> () | _ -> t.waiting <- (request, who) :: t.waiting

let forget t is_gone = t.waiting <- List.filter (fun (_, who) -> not (is_gone who)) t.waiting

(* ---- the words ---- *)

let causers finding = List.sort_uniq compare (List.concat_map Windows.by finding.causes)
let plural n word = Printf.sprintf "%d %s%s" n word (if n = 1 then "" else "s")
let first_line text = match List.filter (( <> ) "") (String.split_on_char '\n' text) with line :: _ -> line | [] -> ""
let first n list = List.filteri (fun i _ -> i < n) list

(* a verdict without its first problem and the lines of its tests: they follow, for whom they concern *)
let head summary =
  let rec until_blank = function [] | "" :: _ -> [] | line :: rest -> line :: until_blank rest in
  let is_of_test line = let line = String.trim line in String.starts_with ~prefix:"✗ " line || String.starts_with ~prefix:"FAIL " line in
  String.concat "\n" (List.filter (fun line -> not (is_of_test line)) (until_blank (String.split_on_char '\n' summary)))

(* An unclaimed problem is everybody's: a person has made it, or a program. *)
let is_its name finding = name = anonymous || match causers finding with [] -> true | names -> List.mem name names

let since_last t name =
  let session = session t name in
  let yours, others = List.partition (is_its name) t.findings in
  let key finding = finding.it.Finding.key in
  let fresh, still = List.partition (fun finding -> not (List.mem (key finding) session.heard)) yours in
  let gone = List.filter (fun known -> not (List.exists (fun finding -> key finding = known) t.findings)) session.heard in
  let news = List.filter (fun (verdict : verdict) -> verdict.number > session.last) t.verdicts in
  let its_own = List.find_opt (fun verdict -> List.exists (made name) verdict.changes) news in
  let knew_nothing = session.heard = [] in
  session.last <- t.number;
  session.heard <- List.map key yours;
  match (if its_own = None && (fresh <> [] || gone <> []) then List.nth_opt news 0 else its_own) with
  | None -> ""
  | Some { summary; _ } when t.findings = [] && knew_nothing -> summary
  | Some { summary; _ } ->
    let shown = 3 in
    let files = first shown (List.sort_uniq compare (List.filter (( <> ) "") (List.map (fun finding -> finding.it.file) others))) in
    let blocks =
      List.map (fun finding -> finding.it.text) (first shown fresh)
      @ (if List.length fresh > shown then [ Printf.sprintf "+%d more new" (List.length fresh - shown) ] else [])
      @ (match still with [] -> [] | known :: _ -> [ Printf.sprintf "still failing, reported before: %d · %s" (List.length still) (first_line known.it.text) ])
      @ (if gone = [] then [] else [ Printf.sprintf "fixed since your last verdict: %d" (List.length gone) ])
      @ if others = [] then [] else [ "not yours (another session's edits): " ^ plural (List.length others) "problem" ^ if files = [] then "" else " in " ^ String.concat ", " files ]
    in
    String.concat "\n" (head summary :: (if blocks = [] then [] else "" :: blocks))

(* Once for each verdict: who says that a problem has to stay is let go. *)
let to_put_right t name =
  let session = session t name in
  let own = List.filter (fun finding -> List.mem name (causers finding)) t.findings in
  if own = [] || session.kept_at = t.number then ""
  else begin
    session.kept_at <- t.number;
    let it, they = if List.length own = 1 then ("it", "it") else ("them", "they") in
    Printf.sprintf "Fennec dev: your edits left %s unresolved:\n%s\nFix %s before finishing (or say why %s must stay)." (plural (List.length own) "problem")
      (String.concat "\n" (List.map (fun finding -> finding.it.text) (first 5 own))) it they
  end

let answers t ~is_deciding ~errors =
  let is_deciding = is_deciding && not (is_beginning t) in
  (* what was saved without coming to a verdict comes to none *)
  if not is_deciding then t.undecided <- [];
  let has_to_wait = function
    | Ended { session; _ } | Leaves { session } -> List.exists (made session) t.undecided
    | Settled -> is_deciding || is_beginning t
    | Began _ -> false
  in
  let still, ready = List.partition (fun (request, _) -> has_to_wait request) t.waiting in
  t.waiting <- still;
  let answer = function
    | Ended { session = name; _ } ->
      let session = session t name in
      let said = since_last t name in
      let failed, last = errors session.errors in
      session.errors <- last;
      let news = said ^ failed in
      if news = "" || session.knows then news else (session.knows <- true; news ^ "\n" ^ t.about)
    | Leaves { session } -> to_put_right t session
    | Settled | Began _ -> ""
  in
  List.rev_map (fun (request, who) -> (who, answer request)) ready

(* ---- tests: a project in which A, B and a person save ---- *)

let%fixture has = Hunt_unit.contains
let%fixture problem file message = Finding.of_diagnostic ~file ~message ~text:(file ^ ": " ^ message)
let%fixture none _ = ("", 0)
let%fixture project () = let t = create ~about:"at 4000" in List.iter (fun name -> (session t name).knows <- true) [ "A"; "B"; anonymous ]; told t ~summary:"ready" ~tests:false ~reads:(fun _ -> []) []; t
let%fixture began t session files = ask t ~now:0. (Began { session; call = "1"; files }) ""
let%fixture ended t ?(is_deciding = false) session files = ask t ~now:0. (Ended { session; call = "1"; files }) session; answers t ~is_deciding ~errors:none
let%fixture verdict t ?(tests = true) ?(reads = fun _ -> []) summary findings = told t ~summary ~tests ~reads findings
let%fixture edit t session file summary findings = began t session [ file ]; saved t [ file ]; verdict t summary findings; match ended t session [ file ] with [ (_, said) ] -> said | _ -> "?"
let%fixture failed = "build failed · a.ml · last good build still serving\n\na.ml:1\nE1"

let%test "who has saved something waits for what comes of it, and who has not is answered at once" =
  let t = project () in
  began t "A" [ "a.ml" ];
  began t "B" [];
  saved t [ "a.ml" ];
  let a = ended t ~is_deciding:true "A" [ "a.ml" ] and b = ended t ~is_deciding:true "B" [] in
  verdict t "a.ml changed · reload" [];
  a = [] && b = [ ("B", "") ] && answers t ~is_deciding:false ~errors:none = [ ("A", "a.ml changed · reload") ]

let%test "a verdict that was there before the hook is told, and once" =
  let t = project () in
  edit t "A" "a.ml" "a.ml changed · reload" [] = "a.ml changed · reload" && ended t "A" [] = [ ("A", "") ]

let%test "a file from which nothing is built is answered with nothing" =
  let t = project () in
  began t "A" [ "notes.md" ];
  ended t "A" [ "notes.md" ] = [ ("A", "") ]

let%test "each hears of its own in full, and of the other's that it is not" =
  let t = project () in
  began t "A" [ "a.ml" ];
  began t "B" [ "b.ml" ];
  saved t [ "a.ml"; "b.ml" ];
  verdict t failed [ problem "a.ml" "E1"; problem "b.ml" "E2" ];
  match ended t "A" [ "a.ml" ] with
  | [ (_, a) ] -> has a "build failed" && has a "a.ml: E1" && has a "not yours (another session's edits): 1 problem in b.ml" && not (has a "b.ml: E2")
  | _ -> false

let%test "what it has heard is a line, what is repaired is counted, and then it is quiet" =
  let t = project () in
  let one = problem "a.ml" "E1" and two = problem "c.ml" "E3" in
  ignore (edit t "A" "a.ml" failed [ one; two ]);
  let second = edit t "A" "a.ml" failed [ one ] in
  has second "still failing, reported before: 1 · a.ml: E1" && has second "fixed since your last verdict: 1"
  && edit t "A" "a.ml" "a.ml · reload" [] = "a.ml · reload\n\nfixed since your last verdict: 1"
  && edit t "A" "a.ml" "a.ml · reload" [] = "a.ml · reload"

let%test "a problem is of who has saved its file, else a file that it reads, else of all who saved" =
  let broken_by ?reads files file =
    let t = project () in
    List.iter (fun (session, file) -> began t session [ file ]; saved t [ file ]) files;
    verdict t ?reads failed [ problem file "E" ];
    List.filter (fun session -> has (snd (List.hd (ended t session []))) (file ^ ": E")) [ "A"; "B" ]
  in
  let both = [ ("A", "link.mli"); ("B", "cart.ml") ] in
  broken_by both "cart.ml" = [ "B" ] && broken_by both "index.mlx" ~reads:(fun _ -> [ "link.mli" ]) = [ "A" ] && broken_by both "index.mlx" = [ "A"; "B" ]

let%test "what a person has broken is everybody's, and holds nobody" =
  let t = project () in
  saved t [ "h.ml" ];
  verdict t failed [ problem "h.ml" "E" ];
  let hears session = has (snd (List.hd (ended t session []))) "h.ml: E" in
  let a = hears "A" and b = hears "B" in
  ask t ~now:0. (Leaves { session = "A" }) "A";
  a && b && answers t ~is_deciding:false ~errors:none = [ ("A", "") ]

let%test "a problem keeps its owner when somebody else saves, and is a new one when it comes back" =
  let t = project () in
  let one = problem "a.ml" "E" in
  ignore (edit t "A" "a.ml" failed [ one ]);
  let b = edit t "B" "a.ml" failed [ one ] in
  verdict t "fine" [];
  has b "not yours" && has (edit t "B" "a.ml" failed [ one ]) "a.ml: E"

let%test "a test that failed still does when none ran, unless its file was saved" =
  let failing = Option.get (Finding.of_test_line "FAIL  adds up (1ms) (a.ml:3)") in
  let after file =
    let t = project () in
    ignore (edit t "A" "a.ml" "a.ml · tests" [ failing ]);
    saved t [ file ];
    verdict t ~tests:false "css" [];
    List.length t.findings
  in
  after "main.css" = 1 && after "a.ml" = 0

let%test "a turn is held once for each verdict, by what its session broke, and after what it saved last is decided" =
  let t = project () in
  let leaves ?(is_deciding = false) session = ask t ~now:0. (Leaves { session }) session; answers t ~is_deciding ~errors:none in
  ignore (edit t "A" "a.ml" failed [ problem "a.ml" "E1" ]);
  let held = leaves "A" in
  let again = leaves "A" and other = leaves "B" in
  began t "A" [ "a.ml" ];
  saved t [ "a.ml" ];
  ask t ~now:0. (Ended { session = "A"; call = "1"; files = [ "a.ml" ] }) "gone";
  forget t (( = ) "gone");
  let early = leaves ~is_deciding:true "A" in
  verdict t failed [ problem "a.ml" "E1" ];
  has (snd (List.hd held)) "your edits left 1 problem unresolved:\na.ml: E1" && again = [ ("A", "") ] && other = [ ("B", "") ] && early = [] && has (snd (List.hd (answers t ~is_deciding:false ~errors:none))) "a.ml: E1"

let%test "a harness without sessions has made all of it" =
  let t = project () in
  saved t [ "b.ml" ];
  let early = ended t ~is_deciding:true anonymous [] in
  verdict t failed [ problem "b.ml" "E2" ];
  early = [] && has (snd (List.hd (answers t ~is_deciding:false ~errors:none))) "b.ml: E2"

let%test "requests that failed are told to each once" =
  let t = project () in
  let errors after = if after < 3 then ("\n1 failed", 3) else ("", 3) in
  let ends session = ask t ~now:0. (Ended { session; call = ""; files = [] }) session; answers t ~is_deciding:false ~errors in
  ends "A" = [ ("A", "\n1 failed") ] && ends "A" = [ ("A", "") ] && ends "B" = [ ("B", "\n1 failed") ]

let%test "nobody waits for the first build, unless that is the question" =
  let t = create ~about:"" in
  saved t [ "a.ml" ];
  ask t ~now:0. Settled "wait";
  let first = ended t ~is_deciding:true "A" [ "a.ml" ] in
  verdict t "ready" [];
  first = [ ("A", "") ] && answers t ~is_deciding:false ~errors:none = [ ("wait", "") ]

let%test "with the first thing that it hears a session is told where the app runs" =
  let t = project () in
  let first = edit t "new" "a.ml" "reload" [] and second = edit t "new" "a.ml" "reload" [] in
  first = "reload\nat 4000" && second = "reload" && ended t "newer" [] = [ ("newer", "") ]
