open Discover_model

let take n xs =
  let rec go n acc = function
    | [] -> List.rev acc
    | _ when n <= 0 -> List.rev acc
    | x :: xs -> go (n - 1) (x :: acc) xs
  in
  go n [] xs

let contains_sub = Normalize.icontains

let uniq_items_by_id xs =
  let seen = Normalize.Table.create 16 in
  List.filter
    (fun (i : public_item) ->
      if Normalize.Table.mem seen i.id then false
      else (
        Normalize.Table.add seen i.id ();
        true))
    xs

(* at most [max_per_source] receipts per file — and one per passage: overlapping windows of the same
   lines share their label, and a second copy of a receipt proves nothing new *)
let limit_evidence_per_source max_per_source xs =
  let counts = Normalize.Table.create 16 and shown = Hashtbl.create 16 in
  List.filter
    (fun (e : evidence) ->
      let n = Option.value (Normalize.Table.find_opt counts e.source.path) ~default:0 in
      if n >= max_per_source || Hashtbl.mem shown (e.source.path, e.label) then false
      else (
        Normalize.Table.replace counts e.source.path (n + 1);
        Hashtbl.replace shown (e.source.path, e.label) ();
        true))
    xs

let family path =
  match String.split_on_char '.' path with
  | a :: b :: _ -> a ^ "." ^ b
  | a :: _ -> a
  | [] -> path

let leaf path =
  match List.rev (String.split_on_char '.' path) with
  | x :: _ -> x
  | [] -> path

let is_facade = is_entry_point

let depth path = List.length (String.split_on_char '.' path)

let hits_in terms ws = List.fold_left (fun acc term -> if Normalize.mem term ws then acc + 1 else acc) 0 terms
let token_hits terms text = hits_in terms (Normalize.words text)

(* an item's words as a card reads it: what it does, its path, its signature, its own doc *)
let item_words_memo : Normalize.Bag.t Normalize.Cache.t = Normalize.Cache.create 4096
let item_words (i : public_item) =
  Normalize.memo item_words_memo i.id (fun () ->
      [ surface_verb i.kind; i.path; Option.value i.signature ~default:""; Retrieve.own_doc i ])

let presentation_score terms seed_ids api_rank (i : public_item) =
  let rank_bonus =
    match Normalize.Table.find_opt api_rank i.id with
    | None -> 0.0
    | Some rank -> max 0.0 (8.0 -. (float_of_int rank *. 0.25))
  in
  let kind_bonus = match i.kind with Value -> 4.0 | Module -> 3.0 | Type -> 0.5 | Module_type -> 1.0 | Exception -> 0.0 | Command | Syntax -> 4.0 in
  (float_of_int (Normalize.Bag.hits terms (item_words i)) *. 10.0)
  +. (float_of_int (token_hits terms i.path) *. 14.0)
  +. (if List.mem i.id seed_ids then 50.0 else 0.0)
  +. rank_bonus +. kind_bonus

let evidence_words_memo : Normalize.Bag.t Normalize.Cache.t = Normalize.Cache.create 8192
let evidence_words (e : evidence) =
  Normalize.memo evidence_words_memo e.id (fun () -> [ e.label; e.text; e.source.path ] @ e.apis)

let evidence_coverage terms e =
  let hits = Normalize.Bag.hits terms (evidence_words e) in
  match terms with [] -> 0.0 | _ -> float_of_int hits /. float_of_int (List.length terms)

let evidence_has_proof evidence =
  List.exists
    (fun e ->
      match e.kind with
      | Example | Test | Doctest | Route -> true
      | Hazard -> false)
    evidence

let confidence (top : Retrieve.api_result option) (second : Retrieve.api_result option) evidence =
  match top with
  | None -> Conf_insufficient
  | Some top ->
    let margin = match second with None -> top.score | Some s -> top.score -. s.score in
    let proof = evidence_has_proof evidence in
    if top.score >= 7.0 && top.coverage >= 0.45 && margin >= 0.5 && proof then High
    else if top.score >= 4.0 && top.coverage >= 0.28 && proof then Medium
    else if top.score >= 3.0 && top.coverage >= 0.20 then Low
    else Conf_insufficient

let confidence_reason = function
  | High -> "public API, docs, and example/test evidence agree"
  | Medium -> "public API matched with supporting evidence"
  | Low -> "some public evidence matched, but confidence is limited"
  | Conf_insufficient -> "no public Fennec API matched strongly enough"

let mentions terms xs = Normalize.has_any terms xs

(* ── generic answer / steps / evidence synthesis ───────────────────────────────────────────────
   There is NO task taxonomy. A card's prose is synthesized from the selected public APIs, their own
   `.mli` docs, and the linked evidence — so a new framework feature needs no new branch here: index
   its `.mli` + an example and discover describes it. *)

(* first sentence of an odoc doc string, lightly de-marked, for one-line prose. *)
let doc_lead = function
  | None -> ""
  | Some doc ->
    let one = doc |> String.split_on_char '\n' |> List.map String.trim |> String.concat " " |> String.trim in
    let s = Normalize.odoc_plain one in
    (match String.index_opt s '.' with
     | Some i when i >= 12 -> String.sub s 0 (i + 1)
     | _ -> if String.length s <= 150 then s else String.sub s 0 150 ^ "…")

let first_use uses = match uses with (i : public_item) :: _ -> i.path | [] -> "the highest-ranked public API"

let next_for_query task (uses : public_item list) =
  ignore task;
  match uses with
  | [] -> []
  | i :: rest ->
    ("fennec discover --why " ^ i.id)
    :: (rest |> take 2 |> List.map (fun (i : public_item) -> "fennec discover --why " ^ i.id))

(* a module's primary constructor — the value you actually start with ([Session.make], [Csrf.make],
   …). Generic: probe the conventional constructor leaves against the index, no per-module table. *)
let constructor_of snapshot (m : public_item) =
  [ "make"; "create"; "v"; "init"; "default"; "empty" ]
  |> List.find_map (fun c -> Retrieve.find_api snapshot ("api:" ^ m.path ^ "." ^ c))

(* A command's starter: its man-page example lines that speak to the task (most term hits first, at
   most two), else its first example — the line to copy is the one doing what was asked. *)
let command_examples terms examples =
  let lines = String.split_on_char '\n' examples |> List.filter (fun l -> String.trim l <> "") in
  let hits l = token_hits terms l in
  match List.filter (fun l -> hits l > 0) lines |> List.stable_sort (fun a b -> compare (hits b) (hits a)) with
  | [] -> (match lines with l :: _ -> l | [] -> examples)
  | best -> String.concat "\n" (take 2 best)

(* how a recommendation reads: an API is reached for, a command is run *)
let reach (i : public_item) =
  match i.kind with
  | Command -> Printf.sprintf "Run `%s`" i.path
  | Syntax -> Printf.sprintf "Write `%s`" i.path
  | _ -> "Reach for " ^ i.path

(* the starter snippet is a REAL signature from the index — the anchor's own when it's a callable, or
   its module's constructor when the anchor is a module. Source-truthful; no hand-written code templates
   to keep in sync with the framework. *)
let starter_for ?(terms = []) snapshot uses =
  let sig_of (i : public_item) = match i.signature with Some s when String.trim s <> "" -> Some s | _ -> None in
  match uses with
  | (i : public_item) :: _ -> (
    match i.kind with
    | Value | Type | Exception -> sig_of i
    | Module | Module_type -> Option.bind (constructor_of snapshot i) sig_of
    | Command -> Option.map (command_examples terms) (sig_of i)
    | Syntax -> sig_of i)
  | [] -> None

let evidence_proof_note evidence =
  if List.exists (fun (e : evidence) -> e.kind = Test) evidence then [ "A framework test backs this." ]
  else if List.exists (fun (e : evidence) -> e.kind = Example || e.kind = Doctest || e.kind = Route) evidence then [ "A framework example backs this." ]
  else []

let answer_for_plan snapshot task uses evidence =
  let anchor_lead = match uses with (i : public_item) :: _ -> doc_lead i.doc | [] -> "" in
  let summary =
    match uses with
    | (i : public_item) :: _ -> (
      match anchor_lead with "" -> Printf.sprintf "%s for %s." (reach i) task | lead -> Printf.sprintf "%s — %s" (reach i) lead)
    | [] -> Printf.sprintf "No strong public API matched %s." task
  in
  let why =
    (* skip the anchor's own doc (already the summary) so Why adds the NEXT API's purpose + proof *)
    let docs =
      uses
      |> List.filter_map (fun (i : public_item) -> match doc_lead i.doc with "" -> None | s -> if s = anchor_lead then None else Some s)
      |> take 2
    in
    take 3 (docs @ evidence_proof_note evidence)
  in
  { summary; why; starter = starter_for ~terms:(Normalize.query task) snapshot uses; copy_next = next_for_query task uses }

let plan_steps uses evidence =
  let api_step (i : public_item) =
    match doc_lead i.doc with "" -> Printf.sprintf "%s." (reach i) | lead -> Printf.sprintf "%s — %s" (reach i) lead
  in
  let api_steps = uses |> take 2 |> List.map api_step in
  let proof_step =
    match List.find_opt (fun (e : evidence) -> e.kind = Test || e.kind = Example || e.kind = Route) evidence with
    | Some e -> [ Printf.sprintf "Follow the worked shape in %s." (Source_ref.to_string e.source) ]
    | None -> [ "Run `--why` on the API above before editing if its signature is unfamiliar." ]
  in
  match api_steps with [] -> [ "Browse the closest public module and follow its example evidence." ] | _ -> api_steps @ proof_step

(* the decision axis for a compare is each side's OWN purpose (its doc) — no hand-coded axis table. *)
let compare_axis left right =
  ( "fit",
    (match doc_lead left.doc with "" -> Printf.sprintf "Use %s when it fits the task directly." left.path | s -> s),
    (match doc_lead right.doc with "" -> Printf.sprintf "Use %s for the adjacent concern." right.path | s -> s) )

let answer_for_compare task left right =
  ignore task;
  let _, left_when, right_when = compare_axis left right in
  {
    summary = Printf.sprintf "Choose %s or %s by which fits — each one's purpose and proof are below." left.path right.path;
    why = List.filter (fun s -> s <> "") [ left_when; right_when ];
    starter = None;
    copy_next = [ "fennec discover --why " ^ left.id; "fennec discover --why " ^ right.id ];
  }

let avoid_notes evidence =
  evidence |> List.filter_map (fun (e : evidence) -> match e.kind with Hazard -> Some e.text | _ -> None) |> take 2

(* evidence ranking for the card: linkage to a selected API + query token overlap + retrieval score +
   a kind prior. No per-file or per-task constants. *)
let evidence_card_score snapshot terms link_rank (r : Retrieve.evidence_result) =
  let e = r.Retrieve.ev and said = Retrieve.window_words snapshot r.at in
  (* a receipt is worth what the use it proves is: proving the headline counts most, a tail use's
     receipt least — so a weak use's windows never crowd out the headline's proof *)
  let link_bonus = match link_rank r.at with Some rank -> max 8.0 (24.0 -. (4.0 *. float_of_int rank)) | None -> 0.0 in
  let overlap = Normalize.Bag.hits terms said.shown in
  (* among windows of one passage, the one whose OWN line says the task leads — the line a receipt shows *)
  let label_hits = Normalize.Bag.hits terms said.headline in
  (* a receipt shows how an APP writes it: an example app's window beats the framework's own internals *)
  let app_bonus = if starts_with e.source.path "examples/" then 25.0 else 0.0 in
  link_bonus
  +. app_bonus
  +. (float_of_int overlap *. 8.0)
  +. (float_of_int label_hits *. 4.0)
  +. (r.score *. 3.0)
  +. (match Retrieve.ranked_kind e with Test -> 8.0 | Example -> 6.0 | Route -> 5.0 | Doctest -> 4.0 | Hazard -> -.20.0)

(* keep an evidence item on the default card if it proves a selected API or genuinely overlaps the
   query — generic, no per-task gate. *)
let evidence_presentable snapshot terms link_rank (r : Retrieve.evidence_result) =
  let linked = link_rank r.Retrieve.at <> None in
  linked || Normalize.Bag.hits terms (Retrieve.window_words snapshot r.at).shown >= 2

let find_api = Retrieve.find_api

(* dedupe an evidence list by id, keeping first occurrence (order-preserving). *)
let uniq_evidence_by_id xs =
  let seen = Normalize.Table.create 16 in
  List.filter
    (fun (e : evidence) ->
      if Normalize.Table.mem seen e.id then false else (Normalize.Table.add seen e.id (); true))
    xs

(* the code of a source window — its OCaml comments blanked (nesting-aware), so a word that only a
   comment says ("publish" in a note about a publish date) is not taken for a call. Line breaks stay,
   so line k of the code is line k of the window. *)
let code_of text =
  let n = String.length text in
  let blank i = if text.[i] = '\n' then '\n' else ' ' in
  (* a window may open inside a comment begun above it: text before an unmatched leading "*)" is comment *)
  let start =
    let find sub = let m = String.length sub in
      let rec f i = if i + m > n then None else if Normalize.sub_at text i sub then Some i else f (i + 1) in f 0 in
    match (find "*)", find "(*") with
    | Some c, Some o when c < o -> c + 2
    | Some c, None -> c + 2
    | _ -> 0
  in
  let b = Buffer.create n in
  for i = 0 to start - 1 do Buffer.add_char b (blank i) done;
  let rec go i depth =
    if i >= n then ()
    else if i + 1 < n && text.[i] = '(' && text.[i + 1] = '*' then (Buffer.add_string b "  "; go (i + 2) (depth + 1))
    else if depth > 0 && i + 1 < n && text.[i] = '*' && text.[i + 1] = ')' then (Buffer.add_string b "  "; go (i + 2) (depth - 1))
    else (Buffer.add_char b (if depth = 0 then text.[i] else blank i); go (i + 1) depth)
  in
  go start 0;
  Buffer.contents b

let%test "code_of blanks comments, nested ones included, and keeps its lines" =
  String.trim (code_of "(* the publish (* stamp *) date *) let x = Pulse.publish c") = "let x = Pulse.publish c"
  && code_of "publish time, set once *)\nlet set_draft s = s" = String.make 25 ' ' ^ "\nlet set_draft s = s"

(* source with every string literal's contents blanked: words inside quotes are data, not calls *)
let without_strings s =
  let b = Bytes.of_string s in
  let in_str = ref false in
  Bytes.iteri
    (fun i c ->
      if c = '"' && (i = 0 || Bytes.get b (i - 1) <> '\\') then in_str := not !in_str
      else if !in_str then Bytes.set b i ' ')
    b;
  Bytes.to_string b

let%test "string literals are data, not code" =
  without_strings {|seed "do not publish yet" ; Pulse.publish c|} = "seed \"" ^ String.make 18 ' ' ^ "\" ; Pulse.publish c"

(* [id] as a whole identifier in source — [publish] in [Pulse.publish c], not in [published_at] *)
let identifier_occurrences ?(applied = false) ?owner ~id text =
  let n = String.length text and m = String.length id in
  let ident c = match c with 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '\'' -> true | _ -> false in
  (* applied: an argument follows ([signal 0], [publish c]) — a call, not a type ([string signal)]) *)
  let arg_follows j =
    j + 1 < n && text.[j] = ' '
    && (match text.[j + 1] with 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '(' | '"' | '~' | '[' | '{' | '!' | '\'' -> true | _ -> false)
  in
  (* qualified by ANOTHER module ([Form.signal] is not [Fur.signal]): not this API *)
  let owner_ok i =
    match owner with
    | Some o when i > 0 && text.[i - 1] = '.' ->
      let j = ref (i - 1) in
      while !j > 0 && ident text.[!j - 1] do decr j done;
      i - 1 - !j = String.length o && Normalize.sub_at text !j o
    | _ -> true
  in
  let at i =
    String.unsafe_get text i = String.unsafe_get id 0
    && Normalize.sub_at text i id
    && (i = 0 || not (ident text.[i - 1]))
    && owner_ok i
    && (i + m = n || not (ident text.[i + m]))
    && ((not applied) || arg_follows (i + m))
  in
  let rec go i acc = if i + m > n then acc else go (i + 1) (if at i then acc + 1 else acc) in
  if m = 0 then 0 else go 0 0

(* [id] occurs in source as a whole identifier ([applied]: as a call) *)
let identifier_at ?applied ?owner ~id text = identifier_occurrences ?applied ?owner ~id text > 0

let%test "a call qualified by another module is not this API" =
  identifier_at ~applied:true ~owner:"fur" ~id:"signal" "let n = Fur.signal 0 and m = signal 1"
  && not (identifier_at ~applied:true ~owner:"fur" ~id:"signal" "let form = Form.signal codec empty")

let%test "an applied identifier is a call, not a type" =
  identifier_at ~applied:true ~id:"signal" "let count = signal 0 in"
  && not (identifier_at ~applied:true ~id:"signal" "~(body : string fur.signal) ()")

let%fixture has_identifier ~id text = identifier_at ~id text

let%test "an identifier matches whole, never inside a longer one" =
  has_identifier ~id:"publish" "pulse.publish task" && not (has_identifier ~id:"publish" "a.published_at <> \"\"")

(* a receipt shown for an API points at the line that CALLS it: the window's first line may be a
   comment or a neighbouring call ([Pulse.insert] above the [Pulse.publish] it proves) *)
let focus_on_call ?owner ~leaf (e : evidence) =
  let code = String.split_on_char '\n' (String.lowercase_ascii (without_strings (code_of e.text))) in
  let raw = String.split_on_char '\n' e.text in
  let first = max 1 (e.source.line - 1) in
  let rec find k = function
    | [] -> None
    | c :: rest -> if identifier_at ~applied:true ?owner ~id:leaf c then Some k else find (k + 1) rest
  in
  match find 0 code with
  | Some k when k < List.length raw ->
    let line = String.trim (List.nth raw k) in
    { e with label = line; source = { e.source with line = first + k } }
  | _ -> e

let%test "a receipt points at the line that calls the API" =
  let e : evidence =
    { id = "x"; kind = Example; package = "p"; label = "(* seed *)"; apis = [];
      text = "(* seed the store *)\nPulse.insert c a;\nPulse.publish c";
      source = Source_ref.make ~path:"server.ml" ~line:11 () }
  in
  let f = focus_on_call ~leaf:"publish" e in
  f.label = "Pulse.publish c" && f.source.line = 12

let compare_card snapshot task terms uses evidence =
  match Select.compare_pair ~task ~terms ~uses ~public_items:snapshot.public_items with
  | None -> None
  | Some (left, right) ->
    let axis, left_when, right_when = compare_axis left right in
    let answer = answer_for_compare task left right in
    (* a compare must show evidence from BOTH sides; the generic plan evidence skews to whichever
       side the query's rarest terms hit (e.g. all Pulse, no Fur). For each compared API pull its
       linked evidence and pick the CANONICAL usage example — the one that names the API's leaf and is
       an example component — then put one of each FIRST, so the card always proves both alternatives. *)
    let best_linked (item : public_item) =
      let leaf = String.lowercase_ascii (leaf item.path) in
      let segments = List.rev (String.split_on_char '.' (String.lowercase_ascii item.path)) in
      let qualified = match segments with l :: m :: _ -> m ^ "." ^ l | _ -> leaf in
      let owner = match segments with _ :: m :: _ -> m | _ -> "" in
      let canonical (e : evidence) =
        (* a window that CALLS the API proves it — by its qualified name best; one that only shares its
           leaf word ("publish" in a comment, or in seed text "do not publish yet") proves nothing *)
        let code = String.lowercase_ascii (without_strings (code_of e.text)) in
        (if contains_sub ~needle:qualified code then 10 else 0)
        + (if identifier_at ~applied:true ~owner ~id:leaf code then 25 else 0)
        + (if identifier_at ~owner ~id:leaf code then 20 else 0)
        + (if contains_sub ~needle:leaf e.label || contains_sub ~needle:leaf e.text then 10 else 0)
        + (match Retrieve.ranked_kind e with
           | Example ->
             (* an app calling it is what the user will write — it outranks any framework internal *)
             if starts_with e.source.path "examples/site/web/components" then 18
             else if starts_with e.source.path "examples/" then 15
             else 4
           | Test -> 3
           | _ -> 0)
      in
      (* the best one; among equals the one that uses the least besides, which shows it best, and then the earliest *)
      (Retrieve.evidence snapshot terms [ ({ item; score = 10.0; coverage = 1.0 } : Retrieve.api_result) ]
       |> List.map (fun (r : Retrieve.evidence_result) -> r.ev))
      @ Retrieve.linked_evidence snapshot item.id
      |> List.fold_left
           (fun best e -> let score = (canonical e, - (List.length e.apis)) in match best with Some (_, top) when top >= score -> best | _ -> Some (e, score))
           None
      |> Option.map (fun (e, _) -> focus_on_call ~owner ~leaf e)
      |> Option.to_list
    in
    let evidence = uniq_evidence_by_id (best_linked left @ best_linked right @ evidence) in
    Some
      (Compare
         {
           task;
           answer;
           left;
           right;
           axis;
           left_when;
           right_when;
           evidence;
           confidence = Medium;
           next = answer.copy_next;
         })

let browse snapshot module_path ~more =
  let prefix = module_path ^ "." in
  let items =
    snapshot.public_items
    |> List.filter (fun i -> i.path = module_path || (String.length i.path > String.length prefix && String.sub i.path 0 (String.length prefix) = prefix))
    |> List.sort (fun a b -> compare a.path b.path)
    |> take (if more then 40 else 16)
  in
  let evidence =
    snapshot.evidence
    |> List.filter (fun (e : evidence) -> List.exists (fun api -> List.exists (fun (i : public_item) -> i.id = api) items) e.apis)
    |> take (if more then 6 else 2)
  in
  let summary =
    match List.find_opt (fun i -> i.path = module_path) snapshot.public_items with
    | Some i -> Option.value i.doc ~default:(module_path ^ " public surface")
    | None -> module_path ^ " public surface"
  in
  Browse { module_path; summary; items; evidence; next = [ "fennec discover --more --browse " ^ module_path ] }

let why snapshot id =
  let api_match (i : public_item) =
    i.id = id || String.length i.id >= String.length id && String.sub i.id 0 (String.length id) = id
  in
  match List.find_opt api_match snapshot.public_items with
  | Some i ->
    Why
      {
        id = i.id;
        title = i.path;
        body =
          List.filter (( <> ) "")
            [
              kind_to_string i.kind ^ " from package " ^ i.package;
              Option.value i.signature ~default:"";
              Option.value i.doc ~default:"";
            ];
        source = Some i.source;
        next = [ "fennec discover --browse " ^ i.path ];
      }
  | None -> (
    match List.find_opt (fun (e : evidence) -> e.id = id || String.length e.id >= String.length id && String.sub e.id 0 (String.length id) = id) snapshot.evidence with
    | Some e ->
      Why
        {
          id = e.id;
          title = e.label;
          body = [ evidence_kind_to_string e.kind ^ " evidence"; e.text ];
          source = Some e.source;
          next = List.map (fun api -> "fennec discover --why " ^ api) e.apis;
        }
    | None ->
      let suggestions =
        snapshot.public_items |> List.map (fun (i : public_item) -> i.id) |> List.filter (fun x -> Normalize.contains_word ~word:(String.lowercase_ascii id) x) |> take 5
      in
      Insufficient
        {
          task = id;
          reason = "no current discover id matched";
          suggestions = (if suggestions = [] then [ "fennec discover \"task phrase\"" ] else suggestions);
          inspect = [];
        })

(* The command channel. A `fennec` command is never USED in OCaml source, so the evidence channel —
   which ranks code windows — cannot surface it however exactly it fits. Commands are few, so each is
   checked against the task directly: one whose own text (purpose, man page, flags) covers EVERY task term
   and whose captioned examples cover at least half is backed by a query-matching example of its own —
   the same seed an API earns from an example that uses it. Best identity match (name + purpose line)
   first. *)
(* the commands and their own evidence, indexed once per snapshot (the evidence list is large) *)
let command_index : (snapshot * (public_item * evidence list) list) option ref = ref None

let commands_of snapshot =
  match !command_index with
  | Some (s, idx) when s == snapshot -> idx
  | _ ->
    let commands = List.filter (fun (i : public_item) -> is_surface_item i.kind) snapshot.public_items in
    let own = Normalize.Table.create 64 in
    List.iter
      (fun (e : evidence) ->
        List.iter (fun id -> if starts_with id "cmd:" || starts_with id "syn:" then Normalize.Table.replace own id (e :: Option.value (Normalize.Table.find_opt own id) ~default:[])) e.apis)
      snapshot.evidence;
    let idx = List.map (fun (i : public_item) -> (i, List.rev (Option.value (Normalize.Table.find_opt own i.id) ~default:[]))) commands in
    command_index := Some (snapshot, idx);
    idx

let command_matches snapshot terms : (public_item * evidence list) list =
  if terms = [] then []
  else
    let share hits = float_of_int hits /. float_of_int (List.length terms) in
    let cov ws = share (List.length (List.filter (fun t -> Normalize.mem t ws) terms)) in
    let cov_bag b = share (Normalize.Bag.hits terms b) in
    commands_of snapshot
    |> List.filter_map (fun ((i : public_item), own) ->
           begin
             let ev_cov = List.fold_left (fun acc e -> max acc (cov_bag (evidence_words e))) 0.0 own in
             (* what it IS — its name and purpose line, not the verb every command shares — must speak to
                the task: a long manual covers any two words by accident ("run code" is not [fennec
                doctor]'s "exit code") *)
             let identity_cov = cov (Normalize.words_of [ i.path; purpose_line i ]) in
             if cov_bag (item_words i) >= 1.0 && ev_cov >= 0.5 && identity_cov >= 0.5 then
               Some ((i, own), (cov (Normalize.words_of [ i.path; purpose_line i ]), ev_cov))
             else None
           end)
    |> List.stable_sort (fun (_, a) (_, b) -> compare b a)
    |> List.map fst

(* the plan for one task text: its terms, what retrieval found, the commands that answer it, and the
   uses the card shows *)
let plan_for snapshot ~more task =
  let terms = Normalize.query task in
  let ordered_terms = Normalize.words task in
  let api_results = Retrieve.apis snapshot terms in
  (* one word that is left of a sentence is covered by whatever has it in its name, which says nothing of the rest: to add a route is not to list them *)
  let is_a_word = List.length (List.filter (( <> ) "") (String.split_on_char ' ' task)) = 1 in
  let commands = if List.compare_length_with terms 1 = 0 && not is_a_word then [] else command_matches snapshot terms in
  (* a test FILE shows how to PROVE a feature: it seeds a testing task, never a building one. An inline
     test is the library's own worked example too (the repo's default caliber): it seeds either. For a
     testing task, though, only tests do — app code shows how the feature is BUILT, not how to test it. *)
  let testing = Select.test_intent terms in
  let may_seed (e : evidence) =
    if testing then e.kind = Test || e.kind = Doctest else e.kind <> Test || not (Source_ref.is_test_path e.source.path)
  in
  (* the best eighty of those that may (a long test file that says the task in every line would leave no
     place to the examples otherwise), but none that says it much worse than the first. Where the task asks
     to choose there are none: an example shows one side, and not which of the two it should be. *)
  let matched_seed_evidence =
    let windows = if Select.comparison_intent task then [] else Retrieve.evidence snapshot terms [] in
    let may = List.to_seq windows |> Seq.filter (fun (r : Retrieve.evidence_result) -> may_seed r.ev) in
    match Seq.uncons may with
    | None -> []
    | Some (best, _) ->
      Seq.take_while (fun (r : Retrieve.evidence_result) -> r.score >= 0.7 *. best.score) may
      |> Seq.take 80
      |> Seq.map (fun (r : Retrieve.evidence_result) -> r.ev)
      |> List.of_seq
  in
  let seed_evidence =
    matched_seed_evidence
    |> List.fold_left
         (fun (acc : evidence list) (e : evidence) ->
           if List.exists (fun (x : evidence) -> x.id = e.id) acc then acc else e :: acc)
         []
    |> List.rev
  in
  let evidence_seed_items : public_item list =
    seed_evidence
    |> List.map (fun (e : evidence) -> (e, evidence_coverage terms e))
    |> List.concat_map (fun ((ev : evidence), cov) ->
           let code = lazy (String.lowercase_ascii (code_of ev.text)) in
           ev.apis
           |> List.filter_map (find_api snapshot)
           |> List.filter (fun (i : public_item) -> not (Retrieve.proves_own ~testing ev i))
           |> List.filter_map (fun (i : public_item) ->
                  if
                    is_facade i.path
                    && (token_hits terms i.path > 0 || (cov >= 0.45 && depth i.path <= 2))
                  then
                    (* the window CALLS it by name — an identifier, so a stop-word leaf ([use]) counts too *)
                    let calls = identifier_occurrences ~id:(String.lowercase_ascii (leaf i.path)) (Lazy.force code) in
                    let leaf_hit = if calls > 0 then 1 else 0 in
                    let score =
                      (cov *. 10.0)
                      +. float_of_int (token_hits terms i.path * 20)
                      +. float_of_int (token_hits terms ev.source.path * 15)
                      (* a one-word name ([signal], [use], [endpoint]) is a module's primary verb; a compound
                         one ([local_remove]) a specific helper — the primary one is what an example teaches *)
                      +. float_of_int (leaf_hit * if String.contains (leaf i.path) '_' then 6 else 28)
                      (* what the window repeats is what it demonstrates ([Paw.use] four times in a pipeline) *)
                      +. float_of_int (6 * (min calls 4 - 1 |> max 0))
                      (* an app's window shows what a user writes; a framework internal shows its plumbing *)
                      +. (if starts_with ev.source.path "examples/" then 15.0 else 0.0)
                      -. float_of_int (depth i.path)
                    in
                    Some (i, score)
                  else None))
    |> List.sort (fun (_, a) (_, b) -> compare b a)
    |> List.map fst
    |> (fun apis -> List.map fst commands @ apis)
    |> uniq_items_by_id
    |> take 4
  in
  let uses : public_item list =
    Select.plan_uses ~surface:(List.map fst commands) ~redirects:(Retrieve.redirects snapshot terms) ~verbatim:(Retrieve.verbatim snapshot ordered_terms) ?rarest:(Retrieve.rarest_term snapshot terms) ~terms:ordered_terms ~more ~api_results ~evidence_seed_items ~public_items:snapshot.public_items ()
  in
  (terms, ordered_terms, api_results, commands, uses)

let query snapshot ~more task =
  let terms, ordered_terms, api_results, commands, uses = plan_for snapshot ~more task in
  (* a compound task — an action and the moment it happens ("send a welcome email when a user signs
     up") — needs both parts answered: after the whole task's head come each clause's own head (the mail
     to send, the signup hook), then the rest. The whole task leads: a clause alone ("run code") can be
     too vague to answer. *)
  let uses =
    match (Select.clauses task, uses) with
    | Some (action, trigger), lead :: _ ->
      let head t = match plan_for snapshot ~more:false t with _, _, _, _, h :: _ -> [ h ] | _ -> [] in
      (* a clause head counts when the whole task agrees: the whole plan found it too, or what it IS (its
         name and lead sentence) speaks to two of the task's words — "run code" alone finds a vague answer *)
      let relevant (h : public_item) =
        List.exists (fun (u : public_item) -> u.id = h.id) uses || token_hits terms (h.path ^ " " ^ purpose_line h) >= 2
      in
      (* the heads in the order the whole task ranks them; one it never found comes after those it did *)
      let rank (h : public_item) =
        let rec go k = function [] -> max_int | (u : public_item) :: rest -> if u.id = h.id then k else go (k + 1) rest in
        go 0 uses
      in
      let heads = List.filter relevant (head action @ head trigger) |> List.stable_sort (fun a b -> compare (rank a) (rank b)) in
      let lead = match heads with h :: _ -> h | [] -> lead in
      (lead :: heads) @ uses |> uniq_items_by_id |> take (List.length uses)
    | _ -> uses
  in
  let evidence_uses = uses in
  let selected_results =
    let selected = Normalize.Table.create (List.length evidence_uses * 2) in
    List.iter (fun (i : public_item) -> Normalize.Table.replace selected i.id ()) evidence_uses;
    api_results
    |> List.filter (fun r -> Normalize.Table.mem selected r.Retrieve.item.id)
  in
  let evidence : evidence list =
    let max_per_source = if more then 2 else 1 in
    let link_rank = Retrieve.link_ranks snapshot (List.map (fun (i : public_item) -> i.id) evidence_uses) in
    Retrieve.evidence snapshot terms selected_results
    |> List.filter (fun r -> more || evidence_presentable snapshot terms link_rank r)
    |> List.map (fun r -> (r.Retrieve.ev, evidence_card_score snapshot terms link_rank r))
    |> List.sort (fun (_, a) (_, b) -> Float.compare b a)
    |> List.map fst
    |> limit_evidence_per_source max_per_source
    |> take (if more then 8 else if Select.comparison_intent task then 2 else 3)
  in
  (* a command at the head: its own examples are the receipt, and the confidence is ITS match — the
     command channel's bar (all terms in its text, its examples on topic) is a high-confidence match *)
  let headline_command = match uses with (i : public_item) :: _ when is_surface_item i.kind -> List.assoc_opt i commands | _ -> None in
  (* a command that answers the whole task heads a card of its peers: beside it, only what ALSO covers
     every task term — an API or a receipt that shares one stray word ("image" in a mailbox comment)
     would read as part of the answer *)
  let covers_all b = List.for_all (fun t -> Normalize.Bag.mem t b) terms in
  let uses =
    match (headline_command, uses) with
    | Some _, head :: rest -> head :: List.filter (fun (i : public_item) -> covers_all (item_words i)) rest
    | _ -> uses
  in
  let evidence =
    match headline_command with
    | Some own ->
      take 3 (own @ List.filter (fun (e : evidence) -> covers_all (Normalize.Bag.of_list (Normalize.words_of [ e.label; e.text ])) && not (List.exists (fun (o : evidence) -> o.id = e.id) own)) evidence)
    | None -> evidence
  in
  let top = match api_results with x :: _ -> Some x | [] -> None in
  let second = match api_results with _ :: x :: _ -> Some x | _ -> None in
  let conf = match headline_command with Some _ -> High | None -> confidence top second evidence in
  let reason =
    match headline_command with
    | Some _ -> (
      match uses with
      | { kind = Syntax; _ } :: _ -> "fennec syntax whose docs and examples cover the task"
      | _ -> "a fennec command whose docs and examples cover the task")
    | None -> confidence_reason conf
  in
  if conf = Conf_insufficient then
    Insufficient
      {
        task;
        reason = confidence_reason conf;
        suggestions = [ "fennec discover --browse Fennec"; "fennec discover \"SSR page\""; "fennec discover \"HTTP test\"" ];
        inspect =
          (Retrieve.evidence snapshot terms []
          |> take 3
          |> List.map (fun r -> { id = r.Retrieve.ev.id; label = r.ev.label; source = r.ev.source }));
      }
  else if Select.comparison_intent task then (
    match compare_card snapshot task ordered_terms uses evidence with
    | Some c -> c
    | None ->
      Plan
        {
          task;
          answer = answer_for_plan snapshot task uses evidence;
          steps = plan_steps uses evidence;
          uses;
          evidence;
          avoid = avoid_notes evidence;
          confidence = conf;
          reason;
          next = next_for_query task uses;
        })
  else
    Plan
      {
        task;
        answer = answer_for_plan snapshot task uses evidence;
        steps = plan_steps uses evidence;
        uses;
        evidence;
        avoid = avoid_notes evidence;
        confidence = conf;
        reason;
        next = next_for_query task uses;
      }

let%fixture tiny_snapshot () =
  {
    schema_version = 1;
    generated_at = "test";
    packages = [ { name = "fennec"; version = "0"; digest = "x" } ];
    public_items =
      [
        { id = "api:Paw.Basic_auth.make"; package = "paw"; library = "paw"; path = "Paw.Basic_auth.make"; kind = Value; signature = Some "val make"; doc = Some "basic authentication middleware"; source = Source_ref.make ~path:"f.mli" ~line:1 () };
        { id = "api:Paw.Endpoint.pipe_matched"; package = "paw"; library = "paw"; path = "Paw.Endpoint.pipe_matched"; kind = Value; signature = Some "val pipe_matched"; doc = Some "run middleware after route match"; source = Source_ref.make ~path:"e.mli" ~line:2 () };
      ];
    api_index = [];
    evidence =
      [
        { id = "test:auth"; kind = Test; package = "fennec"; label = "protect admin route with matched auth"; text = "protect admin route using pipe_matched Basic_auth.make returns 401 while unmatched stays 404"; apis = [ "api:Paw.Basic_auth.make"; "api:Paw.Endpoint.pipe_matched" ]; source = Source_ref.make ~path:"test/t.ml" ~line:3 () };
      ];
    evidence_index = [];
    api_evidence_index = [];
  }

let%test "auth query returns a plan" =
  match query (tiny_snapshot ()) ~more:false "protect admin route with auth" with
  | Plan { uses; confidence; _ } -> uses <> [] && confidence <> Conf_insufficient
  | _ -> false

let run snapshot opts =
  match (opts.browse, opts.why, opts.query) with
  | Some m, _, _ -> browse snapshot m ~more:opts.more
  | _, Some id, _ -> why snapshot id
  | _, _, Some task -> query snapshot ~more:opts.more task
  | _ -> browse snapshot "Fennec" ~more:false
