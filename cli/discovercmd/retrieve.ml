open Discover_model

type api_result = {
  item : public_item;
  score : float;
  coverage : float;
}

type evidence_result = {
  ev : evidence;
  score : float;
  coverage : float;
}

type doc = { words : Normalize.Bag.t }  (* a search document's normalized words *)

type runtime = {
  snapshot : snapshot;
  public_items : public_item array;
  evidence : evidence array;
  api_by_term : (string, int array) Hashtbl.t;
  evidence_by_term : (string, int array) Hashtbl.t;
  evidence_by_api : (string, int array) Hashtbl.t;
  item_by_id : (string, public_item) Hashtbl.t;
  advisory : (public_item * public_item * string) list;
  owner_items : (string, public_item array) Hashtbl.t;
  (* source-file basename (sans ext) → families of the public items DEFINED in that file. Lets an
     evidence file (paw/middleware/session.ml) be attributed to the module it implements (Paw.Session)
     with no hand-maintained file→API table — it's read straight off where each `.mli` lives. *)
  source_owners : (string, string list) Hashtbl.t;
}

let contains_sub = Normalize.icontains

let take n xs =
  let rec go n acc = function
    | [] -> List.rev acc
    | _ when n <= 0 -> List.rev acc
    | x :: xs -> go (n - 1) (x :: acc) xs
  in
  go n [] xs

let uniq_by key xs =
  let seen = Hashtbl.create 32 in
  List.filter
    (fun x ->
      let k = key x in
      if Hashtbl.mem seen k then false
      else (
        Hashtbl.add seen k ();
        true))
    xs

let words text = Normalize.words text

let table_of_postings postings =
  let table = Hashtbl.create (max 16 (List.length postings * 2)) in
  List.iter (fun p -> Hashtbl.replace table p.term p.refs) postings;
  table

(* sentences of a doc: a '.' ends one only before whitespace or the end (so [{!Paw.set_cookie}] and
   [Fur.Data] stay whole), a blank line ends one, and a wrapped line break is just a space *)
let split_sentences text =
  let n = String.length text in
  let b = Buffer.create 80 and out = ref [] in
  let flush () = (match String.trim (Buffer.contents b) with "" -> () | x -> out := x :: !out); Buffer.clear b in
  let is_space c = c = ' ' || c = '\n' || c = '\t' in
  (* only spaces up to the next newline: the line after this one is blank *)
  let rec blank_line_follows j = j < n && (match text.[j] with '\n' -> true | ' ' | '\t' -> blank_line_follows (j + 1) | _ -> false) in
  let rec go i =
    if i >= n then flush ()
    else
      match text.[i] with
      | '.' when i + 1 >= n || is_space text.[i + 1] -> flush (); go (i + 1)
      | '\n' when blank_line_follows (i + 1) -> flush (); go (i + 1)
      | '\n' | '\t' -> Buffer.add_char b ' '; go (i + 1)
      | c -> Buffer.add_char b c; go (i + 1)
  in
  go 0;
  List.rev !out

let%test "sentences keep qualified refs and wrapped lines whole" =
  split_sentences "Set it.  For local UI state (a counter, a\n    toggle) use {!Paw.set_cookie} instead. Next"
  = [ "Set it"; "For local UI state (a counter, a     toggle) use {!Paw.set_cookie} instead"; "Next" ]

(* a REDIRECT says to use the other one in this one's place ("use {!signal} instead"); a plain "use {!x}"
   points at a companion, and leaves the one it is written on standing *)
let redirecting sentence = Normalize.has_any (words sentence) [ "instead"; "prefer"; "rather" ]

(* a doc without its code blocks: [open Hunt.Http] in an example says nothing about opening anything *)
let prose doc =
  let b = Buffer.create (String.length doc) and n = String.length doc in
  let find sub from =
    let k = String.length sub in
    let rec go i = if i + k > n then n else if String.sub doc i k = sub then i + k else go (i + 1) in
    go from
  in
  let rec go i =
    if i < n then
      if i + 1 < n && doc.[i] = '{' && doc.[i + 1] = '[' then go (find "]}" (i + 2))
      else if i + 2 < n && doc.[i] = '{' && doc.[i + 1] = 'v' && (doc.[i + 2] = ' ' || doc.[i + 2] = '\n') then go (find "v}" (i + 2))
      else (Buffer.add_char b doc.[i]; go (i + 1))
  in
  go 0;
  Buffer.contents b

let%test "a doc's prose is what stands around its code blocks" =
  prose "Requests. {[ open Hunt.Http ]} One each, see {!get}. {v (libraries hunt) v}End" = "Requests.  One each, see {!get}. End"

(* an item's OWN doc: its prose minus the sentences that redirect to another item ("for a counter use
   {!signal} instead") — those words describe the other one, and must not make this one match *)
let own_doc_memo : string Normalize.Cache.t = Normalize.Cache.create 4096

let own_doc (i : public_item) =
  match i.doc with
  | None -> ""
  | Some doc -> (
    match Normalize.Cache.find_opt own_doc_memo i.id with
    | Some d -> d
    | None ->
      let doc = prose doc in
      let d =
        if not (Normalize.has_any (words doc) [ "instead"; "prefer"; "rather" ]) then doc
        else split_sentences doc |> List.filter (fun s -> not (redirecting s)) |> String.concat ". "
      in
      Normalize.Cache.add own_doc_memo i.id d;
      d)

(* the words of an item's / evidence's search text, tokenized once per process and found again by id —
   re-tokenizing them on every query was most of discover's time *)
let item_words_memo : Normalize.Bag.t Normalize.Cache.t = Normalize.Cache.create 4096
let evidence_words_memo : Normalize.Bag.t Normalize.Cache.t = Normalize.Cache.create 8192

let memo = Normalize.memo

let item_doc (i : public_item) =
  { words =
      memo item_words_memo i.id (fun () ->
          [ i.path; kind_to_string i.kind; i.package; i.library; Option.value i.signature ~default:"";
            own_doc i; i.source.path ]) }

let extract_doc_refs text =
  let len = String.length text in
  let rec go i acc =
    if i + 2 >= len then List.rev acc
    else if text.[i] = '{' && text.[i + 1] = '!' then
      match String.index_from_opt text (i + 2) '}' with
      | None -> List.rev acc
      | Some j ->
        let raw = String.sub text (i + 2) (j - i - 2) |> String.trim in
        let target =
          raw
          |> String.split_on_char ' '
          |> List.filter (( <> ) "")
          |> function
          | x :: _ -> x
          | [] -> raw
        in
        go (j + 1) (target :: acc)
    else go (i + 1) acc
  in
  go 0 []

let advisory_sentences doc =
  split_sentences doc
  |> List.filter (fun sentence ->
         let ws = words sentence in
         let raw = sentence |> String.lowercase_ascii |> String.split_on_char ' ' in
         Normalize.has_any ws [ "prefer"; "instead" ] || List.mem "use" raw)

(* an odoc reference names an identifier, so it matches at a path-SEGMENT boundary: [{!Conn.set_cookie}]
   is [Paw.Conn.set_cookie], and [{!cookie}] is not [set_cookie] *)
let suffix_match ~suffix path =
  String.equal path suffix
  || (let n = String.length suffix and m = String.length path in
      m > n && path.[m - n - 1] = '.' && String.equal (String.sub path (m - n) n) suffix)

let leaf_of path = match String.rindex_opt path '.' with Some i -> String.sub path (i + 1) (String.length path - i - 1) | None -> path

let root_of_path path =
  match String.split_on_char '.' path with
  | root :: _ -> root
  | [] -> path

(* the API family — the top two path segments ([Paw.Session] from [Paw.Session.make]) — used as a
   prefix to gather an owning module's items. *)
let family_of path =
  match String.split_on_char '.' path with
  | a :: b :: _ -> a ^ "." ^ b
  | a :: _ -> a
  | [] -> path

(* [by_leaf]: items by their last path segment — a reference can only resolve to an item sharing its leaf *)
let resolve_ref by_leaf ~(source : public_item) target =
  let source_root = root_of_path source.path in
  let qualified = contains_sub ~needle:"." target in
  Option.value (Hashtbl.find_opt by_leaf (leaf_of target)) ~default:[]
  |> List.filter (fun (i : public_item) -> suffix_match ~suffix:target i.path)
  |> List.sort (fun (a : public_item) (b : public_item) ->
         let score i =
           (if starts_with i.path "Fennec." || starts_with i.path "Paw." || starts_with i.path "Fur." || starts_with i.path "Pulse." || starts_with i.path "Hunt." then 4.0
            else if starts_with i.path "Fennec_" then -2.0
            else 0.0)
           +. (if (not qualified) && root_of_path i.path = source_root then 12.0 else 0.0)
           +. match i.kind with Module -> 2.0 | Value -> 1.0 | Type -> 0.4 | Exception -> 0.0 | Module_type -> 0.2 | Command | Syntax -> 1.0
         in
         compare (score b) (score a))
  |> function
  | x :: _ -> Some x
  | [] -> None

let advisory_edges public_items =
  let by_leaf = Hashtbl.create 4096 in
  (* built back to front so each bucket keeps index order — ties in the stable sort below resolve as before *)
  List.iter (fun (i : public_item) -> let l = leaf_of i.path in Hashtbl.replace by_leaf l (i :: Option.value (Hashtbl.find_opt by_leaf l) ~default:[])) (List.rev public_items);
  public_items
  |> List.concat_map (fun (source : public_item) ->
         match source.doc with
         | None -> []
         | Some doc ->
           advisory_sentences doc
           |> List.concat_map (fun sentence ->
                  extract_doc_refs sentence
                  |> List.filter_map (fun target ->
                         resolve_ref by_leaf ~source target
                         |> Option.map (fun item -> (source, item, sentence)))))

let runtime_cache : runtime option ref = ref None

let runtime snapshot =
  match !runtime_cache with
  | Some rt when rt.snapshot == snapshot -> rt
  | _ ->
    let public_items = Array.of_list snapshot.public_items in
    let evidence = Array.of_list snapshot.evidence in
    let item_by_id = Hashtbl.create (Array.length public_items * 2) in
    Array.iter
      (fun (item : public_item) ->
        Hashtbl.replace item_by_id item.id item;
        Hashtbl.replace item_by_id item.path item)
      public_items;
    let source_owners = Hashtbl.create (Array.length public_items) in
    Array.iter
      (fun (item : public_item) ->
        let base = Filename.remove_extension (Filename.basename item.source.path) in
        let fam = family_of item.path in
        if base <> "" && fam <> "" then
          let cur = Option.value (Hashtbl.find_opt source_owners base) ~default:[] in
          if not (List.mem fam cur) then Hashtbl.replace source_owners base (fam :: cur))
      public_items;
    let rt =
      {
        snapshot;
        public_items;
        evidence;
        api_by_term = table_of_postings snapshot.api_index;
        evidence_by_term = table_of_postings snapshot.evidence_index;
        evidence_by_api = table_of_postings snapshot.api_evidence_index;
        item_by_id;
        advisory = advisory_edges snapshot.public_items;
        owner_items = Hashtbl.create 32;
        source_owners;
      }
    in
    runtime_cache := Some rt;
    rt

let find_item rt id = Hashtbl.find_opt rt.item_by_id id

let find_api snapshot id = find_item (runtime snapshot) id

let owner_items rt prefix =
  match Hashtbl.find_opt rt.owner_items prefix with
  | Some items -> items
  | None ->
    let items =
      rt.public_items
      |> Array.to_seq
      |> Seq.filter (fun (i : public_item) -> starts_with i.path prefix)
      |> Array.of_seq
    in
    Hashtbl.replace rt.owner_items prefix items;
    items

let evidence_doc (e : evidence) =
  { words =
      memo evidence_words_memo e.id (fun () ->
          [ e.label; e.text; e.package; evidence_kind_to_string e.kind; e.source.path ] @ e.apis) }

let hits_in terms ws = List.fold_left (fun acc term -> if Normalize.mem term ws then acc + 1 else acc) 0 terms
let share terms hits = match terms with [] -> 0.0 | _ -> float_of_int hits /. float_of_int (List.length terms)

(* the share of [terms] a document's words cover — a memoized bag, or a text's words *)
let coverage terms (b : Normalize.Bag.t) = share terms (Normalize.Bag.hits terms b)
let text_coverage terms text = share terms (hits_in terms (words text))
let path_coverage = text_coverage
let token_hits terms text = hits_in terms (words text)

let leaf path =
  match List.rev (String.split_on_char '.' path) with
  | x :: _ -> x
  | [] -> path

let leaf_match terms path = List.mem (String.lowercase_ascii (leaf path)) terms

(* Which API families an evidence file is about. Generated route facts always own the router; every
   other file is attributed to the module it IMPLEMENTS — read off the source-file index, not a
   hand-listed file→API table. (A file that merely USES an API still links through the evidence's own
   `apis`, computed at index time.) *)
let source_owner_prefixes rt (ev : evidence) =
  let route_owner = match ev.kind with Route -> [ "Fur.Router" ] | _ -> [] in
  let base = Filename.remove_extension (Filename.basename ev.source.path) in
  let defined = Option.value (Hashtbl.find_opt rt.source_owners base) ~default:[] in
  uniq_by Fun.id (route_owner @ defined)

let inferred_source_apis rt terms (ev : evidence) =
  let prefixes = source_owner_prefixes rt ev in
  if prefixes = [] then []
  else
    prefixes
    |> List.concat_map (fun prefix -> Array.to_list (owner_items rt prefix))
    |> uniq_by (fun (i : public_item) -> i.id)
    |> List.sort (fun (a : public_item) (b : public_item) ->
           let score i =
             (token_hits terms (leaf i.path) * 4)
             + (token_hits terms i.path * 2)
             + if List.mem i.path prefixes then 5 else 0
             + match i.kind with Module -> 3 | Value -> 1 | Type -> 0 | Exception -> -1 | Module_type -> 0 | Command | Syntax -> 1
           in
           compare (score b) (score a))
    |> take 12

let field_score terms ~path ~doc ~signature ~kind =
  let path_words = words path in
  let doc_words = words doc in
  let sig_words = words signature in
  let kind_words = words kind in
  List.fold_left
    (fun acc term ->
      acc
      +. (if Normalize.mem term path_words then 4.0 else 0.0)
      +. (if Normalize.mem term doc_words then 2.0 else 0.0)
      +. (if Normalize.mem term sig_words then 0.8 else 0.0)
      +. (if Normalize.mem term kind_words then 0.4 else 0.0)
      +. if contains_sub ~needle:term path then 1.5 else 0.0)
    0.0 terms

let doc_score terms doc =
  let doc_words = doc.words in
  let lexical =
    List.fold_left
      (fun acc term ->
        acc
        +. if Normalize.Bag.mem term doc_words then 1.5 else 0.0)
      0.0 terms
  in
  lexical

(* an inline test is a test AND its library's worked example: it ranks as the example it also is — only
   a test FILE ranks as a test. (Which windows seed a testing task is decided by [kind] itself.) *)
let ranked_kind (ev : evidence) = if ev.kind = Test && not (Snapshot_gen.is_test_path ev.source.path) then Example else ev.kind

let source_kind_boost = function
  | Test -> 1.4
  | Example -> 1.2
  | Doctest -> 1.0
  | Route -> 1.0
  | Hazard -> -0.8

let evidence_kind_match terms kind =
  let k = evidence_kind_to_string kind in
  if List.mem k terms then 5.0 else 0.0

let public_prior path =
  let facade =
    if starts_with path "Fennec." then 2.4
    else if starts_with path "Paw." then 2.4
    else if starts_with path "Fur." then 2.2
    else if starts_with path "Pulse." then 2.0
    else if starts_with path "Hunt." then 1.8
    else if starts_with path "fennec " then 2.4
    else if starts_with path "let" || starts_with path "[" then 2.4
    else if starts_with path "Fennec_" then -1.8
    else if starts_with path "Query." then -1.2
    else 0.0
  in
  let depth = List.length (String.split_on_char '.' path) in
  let shallow = if depth <= 2 then 1.2 else if depth = 3 then 0.3 else -.2.5 in
  facade +. shallow

let is_facade = is_entry_point

let posting_refs table term =
  match Hashtbl.find_opt table term with
  | Some refs -> refs
  | None -> [||]

let indexed_refs table terms =
  let term_refs =
    terms
    |> List.filter_map (fun term ->
           match posting_refs table term with
           | [||] -> None
           | refs -> Some (term, refs))
    |> List.sort (fun (_, a) (_, b) -> compare (Array.length a) (Array.length b))
  in
  let term_refs = if List.length term_refs <= 2 then term_refs else take 2 term_refs in
  let seen = Hashtbl.create 64 in
  term_refs
  |> List.concat_map (fun (_, refs) -> Array.to_list refs)
  |> List.filter (fun idx ->
         if Hashtbl.mem seen idx then false
         else (
           Hashtbl.add seen idx ();
           true))

(* items several of the task's words name, however common each word is alone: the two rarest words'
   postings miss [Fur.each] for "render a list of items in a component" ("item", "component" — each
   says "render" and "list"). A count over the postings: cheap, and it only ADDS candidates. *)
let multi_term_refs table terms =
  let terms = List.sort_uniq String.compare terms in
  let need = max 2 ((List.length terms + 1) / 2) in
  if List.length terms < 2 then []
  else
    let counts = Hashtbl.create 256 in
    List.iter
      (fun t -> Array.iter (fun idx -> Hashtbl.replace counts idx (1 + Option.value (Hashtbl.find_opt counts idx) ~default:0)) (posting_refs table t))
      terms;
    Hashtbl.fold (fun idx n acc -> if n >= need then idx :: acc else acc) counts [] |> List.sort compare

let indexed_public_items rt terms =
  if Hashtbl.length rt.api_by_term = 0 then Array.to_list rt.public_items
  else
    let rare = indexed_refs rt.api_by_term terms in
    let seen = Hashtbl.create 64 in
    List.iter (fun i -> Hashtbl.replace seen i ()) rare;
    rare @ List.filter (fun i -> not (Hashtbl.mem seen i)) (multi_term_refs rt.api_by_term terms)
    |> List.filter_map (fun idx ->
           if idx >= 0 && idx < Array.length rt.public_items then Some rt.public_items.(idx) else None)

let indexed_evidence rt terms =
  if Hashtbl.length rt.evidence_by_term = 0 then Array.to_list rt.evidence
  else
    indexed_refs rt.evidence_by_term terms
    |> List.filter_map (fun idx ->
           if idx >= 0 && idx < Array.length rt.evidence then Some rt.evidence.(idx) else None)

let api_linked_evidence rt api_ids =
  if Hashtbl.length rt.evidence_by_api = 0 then []
  else
    let seen = Hashtbl.create 32 in
    api_ids
    |> List.concat_map (fun api_id -> Array.to_list (posting_refs rt.evidence_by_api api_id))
    |> List.filter_map (fun idx ->
           if Hashtbl.mem seen idx then None
           else (
             Hashtbl.add seen idx ();
             if idx >= 0 && idx < Array.length rt.evidence then Some rt.evidence.(idx) else None))

(* [words] holds [phrase] as consecutive words *)
let rec has_phrase phrase words =
  let rec prefix p w = match (p, w) with [], _ -> true | _, [] -> false | x :: p', y :: w' -> String.equal x y && prefix p' w' in
  match words with [] -> false | _ :: rest -> prefix phrase words || has_phrase phrase rest

let%test "a phrase is consecutive words" =
  has_phrase [ "server"; "sent"; "event" ] [ "answer"; "with"; "server"; "sent"; "event"; "stream" ]
  && not (has_phrase [ "server"; "event" ] [ "server"; "sent"; "event" ])

let verbatim snapshot phrase =
  if List.length phrase < 2 then []
  else
    let rt = runtime snapshot in
    Array.fold_right
      (fun (i : public_item) acc -> if has_phrase phrase (words (own_doc i)) then i :: acc else acc)
      rt.public_items []

(* the task's most SPECIFIC word: the one the fewest APIs mention ("mount" in "run code when a component
   mounts", "html" in "send html"). A word no API mentions says nothing about which API to pick. *)
let rarest_term snapshot terms =
  let rt = runtime snapshot in
  terms
  |> List.filter_map (fun t -> match Array.length (posting_refs rt.api_by_term t) with 0 -> None | n -> Some (t, n))
  |> List.sort (fun (_, a) (_, b) -> compare a b)
  |> function (t, _) :: _ when List.length terms >= 2 -> Some t | _ -> None

let linked_evidence snapshot api_id = api_linked_evidence (runtime snapshot) [ api_id ]

let evidence_channel_uncached (snapshot : snapshot) terms : evidence_result list =
  let rt = runtime snapshot in
  let enough_coverage cov source_cov =
    List.length terms <= 2 || cov >= 0.40 || source_cov >= 0.20
  in
  indexed_evidence rt terms
  |> List.map (fun ev ->
         let d = evidence_doc ev in
         let cov = coverage terms d.words in
         let source_cov = path_coverage terms ev.source.path in
         let score = (doc_score terms d +. source_kind_boost (ranked_kind ev) +. evidence_kind_match terms (ranked_kind ev) +. (source_cov *. 12.0)) *. (0.20 +. cov +. (source_cov *. 1.8)) in
         ({ ev; score; coverage = cov } : evidence_result))
  |> List.filter (fun (r : evidence_result) ->
         let source_cov = path_coverage terms r.ev.source.path in
         enough_coverage r.coverage source_cov)
  |> List.filter (fun (r : evidence_result) -> r.score > 0.6)
  |> List.sort (fun (a : evidence_result) (b : evidence_result) -> compare b.score a.score)

(* one entry: the last (snapshot, terms) — a card asks for the same channel several times *)
let evidence_cache : (snapshot * string list * evidence_result list) option ref = ref None

let evidence_channel (snapshot : snapshot) terms : evidence_result list =
  match !evidence_cache with
  | Some (s, t, results) when s == snapshot && List.equal String.equal t terms -> results
  | _ ->
    let results = evidence_channel_uncached snapshot terms in
    evidence_cache := Some (snapshot, terms, results);
    results

let direct_api_channel rt terms : api_result list =
  indexed_public_items rt terms
  |> List.map (fun item ->
         let d = item_doc item in
         let cov = coverage terms d.words in
         let path_cov = path_coverage terms item.path in
         let kind_prior = match item.kind with Module -> 1.0 | Value -> 0.3 | Type -> 0.0 | Exception -> -0.2 | Module_type -> 0.0 | Command | Syntax -> 0.3 in
         let score =
           ((field_score terms ~path:item.path
               ~doc:(own_doc item)
               ~signature:(Option.value item.signature ~default:"")
               ~kind:(kind_to_string item.kind)
             +. doc_score terms d)
            *. (0.20 +. cov +. (path_cov *. 1.5)))
           +. public_prior item.path +. kind_prior
         in
         ({ item; score; coverage = max cov path_cov } : api_result))
  |> List.filter (fun (r : api_result) -> r.score > 0.8)
  |> List.sort (fun (a : api_result) (b : api_result) -> compare b.score a.score)

(** [test_intent terms] — is the task about testing ("write a browser test", "assert …")? Test windows
    seed only such a task. *)
let test_intent terms = Normalize.has_any terms [ "test"; "assert"; "assertion"; "expect"; "spec"; "suite" ]

let rrf ?(k = 60.0) rank = 1.0 /. (k +. float_of_int rank)

(* for a TESTING task, a window in the library an API lives in shows that API as its subject — its own
   inline tests, its plumbing — not as a tool for writing tests: Fur's test of [Browser.focus] says
   nothing about how to press a key in a browser test. (For a building task the same window is the
   library's worked example, and counts.) *)
let proves_own ~testing (ev : evidence) (i : public_item) =
  testing && Filename.dirname i.source.path = Filename.dirname ev.source.path

(* an advisory sentence ("for X use Y instead") applies to a task that matches it *)
let advises terms (source : public_item) (target : public_item) sentence =
  source.id <> target.id && (text_coverage terms sentence >= 0.34 || token_hits terms sentence >= 2)

(* a "use Y instead" turns a task away from its item only where it speaks to the task at least as fully
   as the item's own words do: [let%optimistic]'s "to call a method from the client, use Pulse.call
   instead" sends "call a method from the client" on, but not "optimistic method with client simulation"
   — a task its own doc says whole *)
let redirects_task terms (source : public_item) target sentence =
  advises terms source target sentence
  && redirecting sentence
  && token_hits terms sentence >= hits_in terms (Normalize.words_of [ source.path; own_doc source ])

let apis snapshot terms =
  let rt = runtime snapshot in
  let direct = direct_api_channel rt terms in
  let evs = evidence_channel snapshot terms |> take 80 in
  let advisory = rt.advisory in
  let testing = test_intent terms in
  let evidence_owners =
    evs |> take 20 |> List.concat_map (fun (r : evidence_result) -> source_owner_prefixes rt r.ev) |> uniq_by Fun.id
  in
  let by_api = Hashtbl.create 128 in
  let advisory_penalty = Hashtbl.create 32 in
  List.iteri
    (fun rank (r : api_result) ->
      Hashtbl.replace by_api r.item.id
        (r.item, r.score +. (80.0 *. rrf (rank + 1)), r.coverage))
    direct;
  List.iter
    (fun ((source : public_item), (target : public_item), sentence) ->
      let sentence_cov = text_coverage terms sentence in
      if advises terms source target sentence then (
        let old_score, old_cov =
          match Hashtbl.find_opt by_api target.id with
          | Some (_, s, c) -> (s, c)
          | None -> (0.0, 0.0)
        in
        let target_hits = token_hits terms target.path in
        let leaf_boost = if leaf_match terms target.path then 10.0 else 0.0 in
        let boost = (sentence_cov *. 180.0) +. float_of_int (target_hits * 16) +. (leaf_boost *. 2.0) in
        Hashtbl.replace by_api target.id (target, old_score +. boost, max old_cov sentence_cov);
        if redirects_task terms source target sentence then (
          let penalty = Option.value (Hashtbl.find_opt advisory_penalty source.id) ~default:1.0 in
          Hashtbl.replace advisory_penalty source.id (min penalty 0.30))))
    advisory;
  List.iteri
    (fun rank (r : evidence_result) ->
      let inferred = inferred_source_apis rt terms r.ev |> List.map (fun (i : public_item) -> i.id) in
      let propagate weight api_id =
          match find_item rt api_id with
          | None -> ()
          | Some item when proves_own ~testing r.ev item -> ()
          | Some item ->
            let old_score, old_cov =
              match Hashtbl.find_opt by_api api_id with
              | Some (_, s, c) -> (s, c)
              | None -> (0.0, 0.0)
            in
            let propagated = weight *. ((r.score *. (0.35 +. r.coverage)) +. ((70.0 *. r.coverage) *. rrf (rank + 1))) in
            Hashtbl.replace by_api api_id (item, old_score +. propagated, max old_cov r.coverage)
      in
      List.iter (propagate 10.0) r.ev.apis;
      List.iter (propagate 1.0) inferred)
    evs;
  Hashtbl.fold
    (fun _ (item, score, coverage) acc ->
      let path_cov = path_coverage terms item.path in
      let leaf_hits = token_hits terms (leaf item.path) in
      let path_hits = token_hits terms item.path in
      let specificity = 0.45 +. (coverage *. 0.8) +. (path_cov *. 1.4) in
      let weak_single_match = List.length terms >= 3 && coverage < 0.40 && path_cov < 0.40 in
      let broad_accessor = List.length terms >= 3 && leaf_hits = 1 && path_hits <= 2 in
      (* module ownership aligns an API with the source the matching evidence lives in; a command has no
         module owner, so the alignment test cannot speak for or against it *)
      let owner_aligned =
        evidence_owners = [] || is_surface_item item.kind || List.exists (fun prefix -> starts_with item.path prefix) evidence_owners
      in
      let exact_owner = List.exists (fun prefix -> item.path = prefix) evidence_owners in
      let score =
        ((score *. specificity) +. public_prior item.path +. (float_of_int leaf_hits *. 12.0) +. (float_of_int path_hits *. 2.0))
        *. (if weak_single_match then 0.35 else 1.0)
        *. if broad_accessor then 0.55 else 1.0
      in
      let score = score *. Option.value (Hashtbl.find_opt advisory_penalty item.id) ~default:1.0 in
      let score =
        if evidence_owners = [] then score
        else if exact_owner then score +. 14.0
        else if owner_aligned then score +. 4.0
        else score *. 0.35
      in
      let support = max coverage path_cov in
      let enough_support = List.length terms <= 2 || support >= 0.40 || leaf_hits >= 2 in
      if score > 1.2 && enough_support then ({ item; score; coverage = support } : api_result) :: acc else acc)
    by_api []
  |> fun results ->
  let facade_results = List.filter (fun r -> is_facade r.item.path) results in
  (if List.length facade_results >= 4 then facade_results else results)
  |> List.sort (fun (a : api_result) (b : api_result) -> compare b.score a.score)

(** [redirects snapshot terms] — the redirects that apply to this task: (item, the item its own doc says
    to use instead), wherever that sentence matches the task. *)
let redirects snapshot terms =
  let rt = runtime snapshot in
  List.filter_map
    (fun ((source : public_item), (target : public_item), sentence) ->
      if redirects_task terms source target sentence then Some (source.id, target.id) else None)
    rt.advisory

let evidence snapshot terms api_results =
  let rt = runtime snapshot in
  let api_ids = List.map (fun r -> r.item.id) api_results in
  let selected_prefixes =
    api_results
    |> List.map (fun r ->
           match String.split_on_char '.' r.item.path with
           | a :: b :: _ -> a ^ "." ^ b
           | a :: _ -> a
           | [] -> r.item.path)
    |> uniq_by Fun.id
  in
  let linked_to_selected ev = List.exists (fun id -> List.mem id api_ids) ev.apis in
  let near_selected ev =
    List.exists
      (fun prefix -> List.exists (fun api -> contains_sub ~needle:prefix api) ev.apis || contains_sub ~needle:prefix ev.source.path)
      selected_prefixes
  in
  let score_ev ev =
    let d = evidence_doc ev in
    let cov = coverage terms d.words in
    let source_cov = path_coverage terms ev.source.path in
    let score = (doc_score terms d +. source_kind_boost (ranked_kind ev) +. evidence_kind_match terms (ranked_kind ev) +. (source_cov *. 12.0)) *. (0.20 +. cov +. (source_cov *. 1.8)) in
    ({ ev; score; coverage = cov } : evidence_result)
  in
  let graph_evidence =
    if api_results = [] then []
    else
      api_linked_evidence rt api_ids
      |> List.map score_ev
  in
  evidence_channel snapshot terms @ graph_evidence
  |> uniq_by (fun r -> r.ev.id)
  |> List.map (fun r ->
         let graph = if linked_to_selected r.ev then 4.0 else if near_selected r.ev then 1.2 else 0.0 in
         { r with score = r.score +. graph })
  |> List.filter (fun (r : evidence_result) -> r.score > 1.2 && r.ev.kind <> Hazard)
  |> List.sort (fun (a : evidence_result) (b : evidence_result) -> compare b.score a.score)

let test_item ?doc ?(kind = Value) path =
  {
    id = "api:" ^ path;
    package = "fennec";
    library = "fennec.fur";
    path;
    kind;
    signature = Some "val x";
    doc;
    source = Source_ref.make ~path:"x.mli" ~line:1 ();
  }

let%test "advisory use transfers ranking to referenced API" =
  let data =
    test_item ~kind:Module
      ~doc:
        "Async data resources. Use {!Data} for request/SSR data. Use {!signal} for local browser state such as a counter."
      "Fur.Data"
  in
  let signal =
    test_item
      ~doc:"[signal init] creates local reactive UI state for counters and button clicks."
      "Fur.signal"
  in
  let system_signal =
    test_item ~doc:"A process signal helper." "Hunt.System.signal"
  in
  let snapshot =
    {
      schema_version = 1;
      generated_at = "test";
      packages = [];
      public_items = [ data; system_signal; signal ];
      api_index = [];
      evidence = [];
      evidence_index = [];
      api_evidence_index = [];
    }
  in
  match apis snapshot (Normalize.query "local counter") with
  | top :: _ -> top.item.path = "Fur.signal"
  | [] -> false