open Discover_model

let contains_sub = Normalize.contains

let take n xs =
  let rec go n acc = function
    | [] -> List.rev acc
    | _ when n <= 0 -> List.rev acc
    | x :: xs -> go (n - 1) (x :: acc) xs
  in
  go n [] xs

let uniq_items_by_id xs =
  let seen = Normalize.Table.create 32 in
  List.filter
    (fun (i : public_item) ->
      if Normalize.Table.mem seen i.id then false
      else (
        Normalize.Table.add seen i.id ();
        true))
    xs

let leaf path =
  match List.rev (String.split_on_char '.' path) with
  | x :: _ -> x
  | [] -> path

(* as an app writes it: what [Fennec.Fur] has, [Fur] has *)
let depth path = match String.split_on_char '.' path with "Fennec" :: "Fur" :: (_ :: _ as rest) -> 1 + List.length rest | names -> List.length names

let family path =
  match String.split_on_char '.' path with
  | "Fur" :: _ | [ "Fennec"; "Fur" ] -> "Fur"
  | "Pulse" :: "Live" :: _ -> "Pulse.Live"
  | a :: b :: _ -> a ^ "." ^ b  (* Paw.Conn, Paw.Basic_auth, Fennec.Accounts, Pulse.Mongo, Hunt.Http, … *)
  | a :: _ -> a
  | [] -> path

let item_words_memo : Normalize.Bag.t Normalize.Cache.t = Normalize.Cache.create 4096
let item_words (i : public_item) =
  Normalize.memo item_words_memo i.id @@ fun () ->
    [ surface_verb i.kind; i.path; kind_to_string i.kind; Option.value i.signature ~default:""; Retrieve.own_doc i; i.source.path ]

let token_hits terms text =
  let ws = Normalize.words text in
  List.fold_left (fun acc term -> if Normalize.mem term ws then acc + 1 else acc) 0 terms

let phrase_hits terms path =
  let words = Normalize.words path in
  List.fold_left (fun acc term -> if Normalize.mem term words then acc + 1 else acc) 0 terms

let is_facade_path = is_entry_point

let helper_leaf leaf =
  List.mem (String.lowercase_ascii leaf)
    [ "cookie"; "cookies"; "get"; "set"; "run"; "expect"; "status"; "header"; "headers"; "render"; "handle"; "changed"; "aggregate" ]

(* the segment that NAMES the containing module — the concept the API belongs to. *)
let module_name path =
  match List.rev (String.split_on_char '.' path) with _ :: m :: _ -> m | _ -> ""

(* Generic concept match, the replacement for any hand-maintained "this task → this exact API" table:
   reward query terms that hit the API's LEAF (the action — [send_chunked], [set_cookie]) and its
   containing MODULE (the concept — [Session], [Basic_auth], [Csrf]). This is what makes "add signed
   sessions" surface [Paw.Session(.make)] and "basic auth" surface [Paw.Basic_auth] from the path
   alone — derived from the indexed `.mli` structure, nothing per-task baked in. *)
(* each task term counts ONCE, at its best place: in the leaf (the API's own name) or else in the module
   that owns it — [Paw.Cookie.to_set_cookie] names "cookie" once, not twice *)
let name_match_score terms path =
  let leaf_ws = Normalize.words (leaf path) and mod_ws = Normalize.words (module_name path) in
  List.fold_left
    (fun acc term -> if Normalize.mem term leaf_ws then acc +. 26.0 else if Normalize.mem term mod_ws then acc +. 22.0 else acc)
    0.0 terms

(* A command is named by a word or two ("fennec image") but IDENTIFIED by its one-line doc ("Convert,
   resize, and optimize images — and build favicons") — the line `fennec --help` lists it by. So that
   line counts toward its name: "generate favicons" names [fennec image] the way "set a cookie" names
   [Paw.Conn.set_cookie]. A hit on the command word itself weighs as a leaf hit; a hit only in the
   purpose line — a description, broader than a name — weighs half. *)

(* what a command IS, for the structural bonuses an API reads off its path: its words + purpose line *)
let identity (i : public_item) = if is_surface_item i.kind then i.path ^ " " ^ purpose_line i else leaf i.path

(* the words that NAME a surface item: a command's words or a syntax head's name ([let[@cron]] → cron) *)
(* a VARIANT of another syntax is named by what it adds: [let%test_unit] is [let%test] returning unit,
   so "write a unit test" names [let%test] — [test] belongs to the base, [unit] to the variant. The
   bases are read off the item set once per snapshot: a syntax whose name extends another's by [_x]. *)
let syntax_bases : (public_item list * string Normalize.Table.t) option ref = ref None

let bases_of public_items =
  match !syntax_bases with
  | Some (items, t) when items == public_items -> t
  | _ ->
    let syntax = List.filter (fun (i : public_item) -> i.kind = Syntax) public_items in
    let t = Normalize.Table.create 16 in
    List.iter
      (fun (v : public_item) ->
        List.iter
          (fun (b : public_item) ->
            let base = if String.length b.path > 0 && b.path.[String.length b.path - 1] = ']' then String.sub b.path 0 (String.length b.path - 1) else b.path in
            if b.id <> v.id && starts_with v.path (base ^ "_") then Normalize.Table.replace t v.id b.path)
          syntax)
      syntax;
    syntax_bases := Some (public_items, t);
    t

let is_variant (i : public_item) = match !syntax_bases with Some (_, t) -> Normalize.Table.mem t i.id | None -> false

let named_words (i : public_item) =
  let words = List.filter (fun w -> w <> "let") (Normalize.words i.path) in
  let words =
    match Option.bind !syntax_bases (fun (_, t) -> Normalize.Table.find_opt t i.id) with
    | Some base -> List.filter (fun w -> not (Normalize.mem w (Normalize.words base))) words
    | None -> words
  in
  words

(* the verb ("run", "write") is how a surface item is USED, shared by every one of its kind — it
   describes, it does not name: "run code when a component mounts" names no command *)
let command_name_score terms (i : public_item) =
  let named = named_words i and described = surface_verb i.kind :: Normalize.words (purpose_line i) in
  List.fold_left
    (fun acc term -> if Normalize.mem term named then acc +. 26.0 else if Normalize.mem term described then acc +. 13.0 else acc)
    0.0 terms

(* A name that says more than the task is of something narrower: "session" asks for [Paw.Session], and not for
   [Accounts.session_doc] or [Accounts.Mfa.session]. So many of its words, without the first one, which only says
   whose it is, are not in the task. *)
let words_beyond terms path =
  match String.split_on_char '.' path with
  | [] | [ _ ] -> 0
  | "Fennec" :: "Fur" :: (_ :: _ as names) | _ :: names -> List.length (List.filter (fun w -> not (Normalize.mem w terms)) (List.sort_uniq String.compare (Normalize.code_words (String.concat "." names))))

let%test "what a name says beyond the task" =
  let beyond = words_beyond (Normalize.query "session") in
  beyond "Paw.Session" = 0 && beyond "Fennec.Accounts.session_doc" = 2 && beyond "Paw.Session.make" = 1 && beyond "Fennec.Fur.Session" = 0

let name_score terms (i : public_item) = if is_surface_item i.kind then command_name_score terms i else name_match_score terms i.path

(* PURPOSE match: query terms found in the API's `.mli` doc. This is what disambiguates a coincidental
   name collision from the real intent — "local counter" hits [Fur.Data.local] by leaf but [Fur.signal]
   by DOC ("create a local reactive signal"), and the doc is the truth. Capped so a long doc can't run
   away with it. *)
let doc_match_score terms (i : public_item) =
  let hits = token_hits terms (Retrieve.own_doc i) in
  float_of_int (min hits 4) *. 11.0

let first_leaf_term_position terms ident =
  let leaf_words = Normalize.words ident in
  let rec go index = function
    | [] -> None
    | term :: rest ->
      if Normalize.mem term leaf_words then Some index else go (index + 1) rest
  in
  go 0 terms

let task_order_bonus terms (i : public_item) =
  match first_leaf_term_position terms (identity i) with
  | None -> 0.0
  | Some index -> max 0.0 (32.0 -. (float_of_int index *. 4.0))

let kind_bonus = function
  | Value -> 5.0
  | Module -> 4.0
  | Type -> -.4.0
  | Module_type -> -.2.0
  | Exception -> -.8.0
  | Command | Syntax -> 5.0

(* a module — or a command, the CLI's top-level entry point — that the task names twice anchors the card *)
let module_anchor_bonus terms (i : public_item) =
  match i.kind with
  | (Command | Syntax) when Normalize.Bag.hits terms (item_words i) >= 2 -> 16.0
  | Module when depth i.path <= 3 && Normalize.Bag.hits terms (item_words i) >= 2 -> 16.0
  | Module when depth i.path <= 2 && Normalize.Bag.hits terms (item_words i) >= 1 -> 8.0
  | _ -> 0.0

let internal_doc_penalty (i : public_item) =
  match i.doc with
  | None -> 0.0
  | Some doc ->
    (* docs wrap: "NOT for\n      userland" — match the phrases over collapsed whitespace *)
    let text =
      String.lowercase_ascii doc |> String.split_on_char '\n' |> List.map String.trim |> String.concat " "
    in
    (* the bare word counts only in the LEAD sentence — where a doc declares its item internal ("Internal:
       …", "(internal) …"); further in, "internal" describes something else (Http's doc pointing past
       [For_test] at "this package's pure internals" must not sink the module the doc recommends) *)
    let lead = match String.index_opt text '.' with Some i -> String.sub text 0 i | None -> text in
    if
      starts_with text "{1 internal"
      || token_hits [ "internal" ] lead > 0
      || contains_sub ~needle:"not stable" text
      || contains_sub ~needle:"do not depend" text
      || contains_sub ~needle:"subject to change" text
      || contains_sub ~needle:"not for userland" text
    then -.180.0
    else 0.0

let test_intent = Retrieve.test_intent

let score_item ?(surface_rank = Normalize.Table.create 1) ?(bridged = false) terms seed_ids api_rank (i : public_item) =
  (* retrieval ranks what code windows USE; a command is never used in code, so a surface item — command
     or syntax — also earns rank from its own channel (all task terms in its text, its examples on topic),
     its place there worth what a place in retrieval is: the better of the two counts *)
  let rank_bonus =
    let of_rank r = max 0.0 (24.0 -. (float_of_int r *. 0.6)) in
    let retrieved = match Normalize.Table.find_opt api_rank i.id with Some r when i.kind <> Command -> of_rank r | _ -> 0.0 in
    let channel = match Normalize.Table.find_opt surface_rank i.id with Some r -> of_rank (r * 10) | None -> 0.0 in
    max retrieved channel
  in
  (* an API that a query-matching EXAMPLE actually uses is strong evidence it's the right one — this is
     the bridge when the user's words ("counter") differ from the API name ("signal"). When another
     candidate's own text already says the whole task, there is no gap to bridge: a seed that does not
     say it too is an example touching one of the words ([Mail.send] for "send json from a handler"). *)
  let covers_task = Normalize.Bag.hits terms (item_words i) >= List.length (List.sort_uniq String.compare terms) in
  let seed_bonus = if not (List.mem i.id seed_ids) then 0.0 else if bridged && not covers_task then 20.0 else 50.0 in
  let helper_penalty =
    if helper_leaf (leaf i.path) && phrase_hits terms i.path <= 1 && token_hits terms (Retrieve.own_doc i) < 2 then -.28.0
    else 0.0
  in
  (* the test package (hunt) answers test tasks, not build tasks — one library-role rule. Strong
     enough to sink a test assertion that lexically matches a build query ("response body" → response_body). *)
  let test_tool_penalty = if i.package = "hunt" && not (test_intent terms) then -.75.0 else 0.0 in
  name_score terms i
  +. doc_match_score terms i
  +. test_tool_penalty
  +. seed_bonus
  +. rank_bonus
  +. task_order_bonus terms i
  +. (float_of_int (Normalize.Bag.hits terms (item_words i)) *. 7.0)
  (* an item whose own text covers the WHOLE task answers it; one sharing a word by name only touches it *)
  (* worth more the longer the task: saying all of four words is rarer than all of two *)
  +. (let n = List.length (List.sort_uniq String.compare terms) in
      if n >= 2 && Normalize.Bag.hits terms (item_words i) = n then 15.0 *. float_of_int n else 0.0)
  +. (float_of_int (if is_surface_item i.kind then token_hits terms (String.concat " " (named_words i)) else phrase_hits terms i.path) *. 9.0)
  +. kind_bonus i.kind
  +. module_anchor_bonus terms i
  +. (if is_facade_path i.path then 8.0 else -.20.0)
  -. (float_of_int (max 0 (depth i.path - 3)) *. 6.0)
  -. (if is_surface_item i.kind then 0.0 else float_of_int (min 4 (words_beyond terms i.path)) *. 6.0)
  +. helper_penalty
  +. internal_doc_penalty i
  (* the plain form leads its variants when they fit alike *)
  -. (if is_variant i then 6.0 else 0.0)

(* How many items of one API family may share the visible list. A flat small cap keeps the card
   diverse (the set_cookie/delete_cookie pair, the endpoint/pipe_matched pair) without a per-family
   table — two members of a family is enough to orient, the rest is drilldown. A module and the value that
   makes it ([Pulse.Collection], [Pulse.collection]) are one thing, and take one place. *)
let family_cap _terms _fam = 2

let select_diverse terms limit scored =
  let counts = Normalize.Table.create 16 in
  let twin (a : public_item) (b : public_item) = a.path <> b.path && String.lowercase_ascii a.path = String.lowercase_ascii b.path in
  let rec go acc = function
    | [] -> List.rev acc
    | _ when List.length acc >= limit -> List.rev acc
    | (item, _) :: rest when List.exists (twin item) acc -> go acc rest
    | (item, _) :: rest ->
      let fam = family item.path in
      let count = Option.value (Normalize.Table.find_opt counts fam) ~default:0 in
      if count >= family_cap terms fam then go acc rest
      else (
        Normalize.Table.replace counts fam (count + 1);
        go (item :: acc) rest)
  in
  go [] scored

let plan_uses ?(surface = []) ?(redirects = []) ?(verbatim = []) ?rarest ~terms ~more ~api_results ~evidence_seed_items ~public_items () =
  ignore public_items;
  ignore (bases_of public_items);
  let api_rank = Normalize.Table.create 64 in
  List.iteri (fun rank r -> Normalize.Table.replace api_rank r.Retrieve.item.id rank) api_results;
  let surface_rank = Normalize.Table.create 8 in
  List.iteri (fun rank (i : public_item) -> Normalize.Table.replace surface_rank i.id rank) surface;
  let seed_ids = List.map (fun (i : public_item) -> i.id) evidence_seed_items in
  (* candidates are the retrieved APIs (lexical match over the whole index) plus the APIs that
     source-backed evidence points at — re-ranked for PRESENTATION by [score_item]. No hand-seeded
     "this query always includes X" list: if an API belongs on the card, retrieval or its evidence
     surfaced it. *)
  let redirected =
    List.filter_map (fun (_, t) -> List.find_opt (fun (i : public_item) -> i.id = t) public_items) redirects
  in
  let candidates =
    (* the top of retrieval, by far more than a card has room for (what the framework itself calls all the time stands high there), plus, however low their score, every result that covers the WHOLE task and every
       one whose name of several words the task says in full ([has_role]: "check if a user has a role"):
       evidence propagation inflates heavily-used APIs, and these must still be weighed *)
    let said (i : public_item) =
      match Normalize.words (leaf i.path) with [] | [ _ ] -> false | name -> List.for_all (fun w -> Normalize.mem w terms) name
    in
    let sure =
      api_results
      |> List.filter_map (fun (r : Retrieve.api_result) -> if r.coverage >= 1.0 || said r.item then Some r.item else None)
    in
    evidence_seed_items @ (api_results |> take 160 |> List.map (fun r -> r.Retrieve.item)) @ redirected @ verbatim @ sure
    |> uniq_items_by_id
    |> List.filter (fun i -> is_facade_path i.path)
  in
  (* a SHADOWED API yields: when a shallower candidate in the same top namespace carries the same leaf
     ([Pulse.publish] over [Pulse.Live.Client.publish]), the deeper one is the layer the facade wraps —
     still reachable via --browse/--more, never the headline. Structural, read off the paths alone. *)
  let shadowed (i : public_item) =
    let top p = match String.split_on_char '.' p with t :: _ -> t | [] -> p in
    List.exists
      (fun (o : public_item) -> o.id <> i.id && depth o.path < depth i.path && top o.path = top i.path && leaf o.path = leaf i.path && o.kind = i.kind)
      candidates
  in
  (* outside a testing task, a test tool yields to the framework's own of the same name: "open a websocket" is
     [Paw.Websocket], not the client a test connects with. And a module without a word on what it is for yields to one that says it:
     [Paw.Csrf], not the place where [Fur.Csrf] gets the token from *)
  let outranked (i : public_item) =
    let namesake (o : public_item) = o.id <> i.id && String.lowercase_ascii (leaf o.path) = String.lowercase_ascii (leaf i.path) in
    (i.package = "hunt" && (not (test_intent terms)) && List.exists (fun (o : public_item) -> o.package <> "hunt" && namesake o) candidates)
    || (i.kind = Module && i.doc = None && List.exists (fun (o : public_item) -> o.kind = Module && o.doc <> None && namesake o) candidates)
  in
  (* some candidate's own text says every word of the task: the answer is in the index's own words. A single word may stand anywhere by
     accident, so it counts only where the text says what the thing is, in its first line ("Adds middleware: …") *)
  let bridged =
    match List.sort_uniq String.compare terms with
    | [ word ] -> List.exists (fun i -> Normalize.mem word (Normalize.words (purpose_line i))) candidates
    | words -> List.exists (fun i -> Normalize.Bag.hits terms (item_words i) >= List.length words) candidates
  in
  let scored =
    candidates
    |> List.map (fun i -> (i, score_item ~surface_rank ~bridged terms seed_ids api_rank i
                         -. (if shadowed i || outranked i then 60.0 else 0.0)
                         (* its own doc says to use another for this task: it yields, the other leads *)
                         -. (if List.exists (fun (s, _) -> s = i.id) redirects then 60.0 else 0.0)
                         +. (if List.exists (fun (_, t) -> t = i.id) redirects then 30.0 else 0.0)
                         (* its own doc says the task verbatim ("Server-Sent Events"): stronger than a name sharing ONE of its words *)
                         +. (if List.exists (fun (v : public_item) -> v.id = i.id) verbatim then 80.0 else 0.0)
                         (* NAMED by the task's most specific word: [Fur.on_mount] for "…when a component mounts" *)
                         +. (match rarest with Some t when Normalize.mem t (Normalize.words (identity i)) -> 20.0 | _ -> 0.0)))
    (* a redirect is decisive: an item whose own doc says "for this, use that instead" never outranks that *)
    |> (fun l ->
         let score_of id = List.find_map (fun ((i : public_item), sc) -> if i.id = id then Some sc else None) l in
         List.map
           (fun ((i : public_item), sc) ->
             let cap =
               List.fold_left
                 (fun cap (src, tgt) -> if src = i.id then match score_of tgt with Some t -> min cap (t -. 1.0) | None -> cap else cap)
                 sc redirects
             in
             (i, cap))
           l)
    |> List.sort (fun (_, a) (_, b) -> compare b a)
  in
  (* a relevance floor relative to the headline: what scores under a third of it matched a stray word
     ("image" in a mailbox comment), not the task — it would only dilute the card. --more lifts it. *)
  let scored =
    match scored with
    | (_, top) :: _ when (not more) && top > 0.0 -> List.filter (fun (_, sc) -> sc >= top /. 3.0) scored
    | _ -> scored
  in
  select_diverse terms (if more then 8 else 4) scored

let%test "selects action leaves for response cookie task" =
  let src = Source_ref.make ~path:"x" ~line:1 () in
  let item path doc = { id = "api:" ^ path; package = "fennec"; library = "fennec"; path; kind = Value; signature = None; doc = Some doc; source = src } in
  let set = item "Paw.Conn.set_cookie" "Set a response cookie" in
  let del = item "Paw.Conn.delete_cookie" "Expire a response cookie" in
  let read = item "Paw.Conn.cookie" "Read a request cookie" in
  let api_results = List.map (fun item -> ({ Retrieve.item; score = 1.0; coverage = 1.0 } : Retrieve.api_result)) [ read; set; del ] in
  match plan_uses ~terms:(Normalize.query "set and delete a response cookie") ~more:false ~api_results ~evidence_seed_items:[] ~public_items:[ read; set; del ] () with
  | a :: b :: _ -> a.path = "Paw.Conn.set_cookie" && b.path = "Paw.Conn.delete_cookie"
  | _ -> false

let words_of s = Normalize.query s

(* a task ASKS TO CHOOSE: "X vs Y", "choose …", "when to use …", "which …" — not merely a "when" clause
   ("run code when a component mounts" is a plan with a condition, not a comparison) *)
let comparison_intent task =
  let lower = " " ^ String.lowercase_ascii task ^ " " in
  let has sub =
    let n = String.length sub and m = String.length lower in
    let rec go i = i + n <= m && (String.sub lower i n = sub || go (i + 1)) in
    go 0
  in
  List.exists has [ " vs "; " vs. "; " versus "; " choose "; " when to "; " when should "; " which " ]

let%test "a when-clause is a condition, a when-to is a choice" =
  comparison_intent "choose Pulse live data vs local Fur state"
  && comparison_intent "when to use a signal or a resource"
  && not (comparison_intent "run code when a component mounts")
  && not (comparison_intent "send a welcome email when a user signs up")

(* a COMPOUND task: an action and the moment it happens — "send a welcome email | when a user signs up".
   Split at the first trigger word; a comparison ("when to use …") is not a trigger. *)
let clauses task =
  if comparison_intent task then None
  else
    let lower = String.lowercase_ascii task in
    let n = String.length lower in
    let rec find = function
      | [] -> None
      | sep :: rest -> (
        let m = String.length sep in
        let rec scan i = if i + m > n then None else if String.sub lower i m = sep then Some i else scan (i + 1) in
        match scan 0 with
        | Some i ->
          let action = String.trim (String.sub task 0 i) and trigger = String.trim (String.sub task (i + m) (n - i - m)) in
          if action = "" || trigger = "" then None else Some (action, trigger)
        | None -> find rest)
    in
    find [ " when "; " whenever "; " as soon as "; " once " ]

let%test "a compound task splits into its action and its trigger" =
  clauses "send a welcome email when a user signs up" = Some ("send a welcome email", "a user signs up")
  && clauses "run code when a component mounts" = Some ("run code", "a component mounts")
  && clauses "when to use a signal or a resource" = None
  && clauses "set a cookie" = None

let split_compare_task task =
  let lower = String.lowercase_ascii task in
  let separators = [ " vs "; " versus "; " when to "; " choose " ] in
  let rec find_sep = function
    | [] -> None
    | sep :: rest -> (
      match String.index_from_opt lower 0 sep.[1] with
      | None -> find_sep rest
      | Some _ ->
        let n = String.length sep in
        let rec scan i =
          if i + n > String.length lower then None
          else if String.sub lower i n = sep then Some (i, n)
          else scan (i + 1)
        in
        match scan 0 with Some _ as x -> x | None -> find_sep rest)
  in
  match find_sep separators with
  | None -> (words_of task, words_of task)
  | Some (i, n) ->
    let left = String.sub task 0 i in
    let right = String.sub task (i + n) (String.length task - i - n) in
    (words_of left, words_of right)

let best_for_terms terms items =
  let fake_rank = Normalize.Table.create 16 in
  items
  |> List.map (fun i -> (i, score_item terms [] fake_rank i))
  |> List.sort (fun (_, a) (_, b) -> compare b a)
  |> List.map fst

let prefer_compare_order terms a b =
  let has x = Normalize.has_any terms [ x ] in
  if (has "local" || has "state") && family a.path = "Fur" then (a, b)
  else if (has "local" || has "state") && family b.path = "Fur" then (b, a)
  else (a, b)

let compare_pair ~task ~terms ~uses ~public_items =
  let left_terms, right_terms = split_compare_task task in
  (* each side is the best of its family, whether or not it stood on the card already *)
  let families = List.sort_uniq String.compare (List.map (fun (i : public_item) -> family i.path) uses) in
  let pool = uniq_items_by_id (uses @ public_items) |> List.filter (fun (i : public_item) -> is_facade_path i.path && List.mem (family i.path) families) in
  let left_candidates = best_for_terms left_terms pool in
  let right_candidates = best_for_terms right_terms pool in
  match left_candidates with
  | [] -> None
  | left :: _ -> (
    match List.find_opt (fun i -> family i.path <> family left.path) right_candidates with
    | None -> (
      match List.find_opt (fun i -> family i.path <> family left.path) pool with
      | None -> None
      | Some right -> Some (prefer_compare_order terms left right))
    | Some right -> Some (prefer_compare_order terms left right))
