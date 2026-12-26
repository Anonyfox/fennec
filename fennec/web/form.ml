(* Typed form INPUT over the Sift model — the input half of a handler. The stringly request a form
   (or query string) submits is COERCED into the shape's BSON (driven by [Sift.view]) and run through
   the codec's full decode + validation, so a handler gets a typed value with the model's refinements
   ([@non_empty]/[@max_len]/[@email]/[@min]…) enforced and per-field errors for re-rendering. No HTML
   building: forms are authored as plain .mlx markup; this module only READS the request. *)

module Conn = Paw.Conn

(* ── one Form, both surfaces ──────────────────────────────────────────────────────────────────────
   Re-export the CLIENT form primitive ({!Fennec_fur_form}) so a server-rendered handler and a browser
   SPA component reach the SAME [Form.signal] / [Form.input_attrs] under the same name, validating the
   SAME ['a Sift.t] with the SAME [Sift.error] codes/paths. The codec-driven HTML5 attrs ([input_attrs]/
   [field_attrs]) let a server-rendered <input> carry its [required]/[maxlength]/[type=email] straight
   off the codec — no hand-duplication. ([field_errors] keeps THIS module's (field, errors) -> messages
   shape; the client form's reactive [field_error]/[field_errors] live on [fennec.fur.form] for clients.)
   We name it [Fur_form] (not bare [Form]) because THIS unit IS [Fennec_web.Form] — it cannot reference
   the global [Form] from inside itself; [Fur_form] is the same module under a collision-free name. *)
type 'a live = 'a Fur_form.t

let signal = Fur_form.signal
let input_attrs = Fur_form.input_attrs
let field_attrs = Fur_form.field_attrs

(* strip refinement wrappers to the structural kind (for the coercion message) *)
let rec strip (v : Sift.view) : Sift.view = match v with Sift.V_check (_, inner) -> strip inner | v -> v

(* HTML checkbox / truthy-string semantics: a checked box submits "on" (absent when unchecked) *)
let truthy s =
  match String.lowercase_ascii (String.trim s) with "on" | "true" | "1" | "yes" | "checked" -> true | _ -> false

(* coerce ONE submitted string into the BSON the codec expects for [view]; [None] = uncoercible *)
let rec coerce (view : Sift.view) (s : string) : Bson.t option =
  match view with
  | Sift.V_string | Sift.V_id | Sift.V_bson -> Some (Bson.str s)
  | Sift.V_int -> Option.map Bson.int (int_of_string_opt (String.trim s))
  | Sift.V_float -> Option.map Bson.float (float_of_string_opt (String.trim s))
  | Sift.V_bool -> Some (Bson.bool (truthy s))
  | Sift.V_date -> Option.map (fun ms -> Bson.Date ms) (Int64.of_string_opt (String.trim s))
  | Sift.V_option inner -> if String.trim s = "" then Some Bson.Null else coerce inner s
  | Sift.V_check (_, inner) -> coerce inner s
  | Sift.V_unit -> Some Bson.Null
  | Sift.V_list _ | Sift.V_map _ | Sift.V_obj _ | Sift.V_variant _ -> None

let coerce_msg (view : Sift.view) =
  match strip view with Sift.V_int | Sift.V_float -> "must be a number" | Sift.V_date -> "must be a date" | _ -> "invalid value"

(* the structural kind with check AND option wrappers peeled (for dispatch) *)
let rec kind (v : Sift.view) : Sift.view = match v with Sift.V_check (_, i) | Sift.V_option i -> kind i | i -> i

(* Parse a [(key, value)] assoc (as a form/query produces) into the codec's type. Repeated keys feed
   a list field; dotted keys ([author.name]) feed a nested record; an absent checkbox reads [false];
   an absent non-bool field defers to the codec's required/optional/default rule. A coercion failure
   is reported per-field (full path); its redundant "missing" decode error is suppressed. *)
let parse_assoc (c : 'a Sift.t) (data : (string * string) list) : ('a, Sift.error list) result =
  match Sift.view c with
  | Sift.V_obj top_fields ->
      let coerce_errs = ref [] and failed = ref [] in
      let add_fail path msg =
        failed := path :: !failed;
        coerce_errs := Sift.err ~code:"coerce" path msg :: !coerce_errs
      in
      let values_of key = List.filter_map (fun (k, v) -> if k = key then Some v else None) data in
      let rec build fields path key : (string * Bson.t) list =
        List.filter_map
          (fun (name, _required, shape) ->
            let k = if key = "" then name else key ^ "." ^ name in
            let p = path @ [ name ] in
            match kind shape with
            | Sift.V_bool -> Some (name, Bson.bool (match values_of k with v :: _ -> truthy v | [] -> false))
            | Sift.V_list inner ->
                let elems =
                  List.filter_map
                    (fun v -> match coerce inner v with Some b -> Some b | None -> add_fail p (coerce_msg inner); None)
                    (values_of k)
                in
                Some (name, Bson.array elems)
            | Sift.V_obj subfields ->
                let kvs = build subfields p k in
                if kvs = [] then None else Some (name, Bson.Document kvs)
            | _ -> (
                match values_of k with
                | [] -> None
                | v :: _ -> ( match coerce shape v with Some b -> Some (name, b) | None -> add_fail p (coerce_msg shape); None)))
          fields
      in
      let bson_fields = build top_fields [] "" in
      (match Sift.decode c (Bson.Document bson_fields) with
      | Ok v -> if !coerce_errs = [] then Ok v else Error (List.rev !coerce_errs)
      | Error es ->
          let es' = List.filter (fun (e : Sift.error) -> not (List.mem e.path !failed)) es in
          Error (List.rev !coerce_errs @ es'))
  (* a form with no fields of its own — a file upload, a confirm button: [let codec = Sift.unit] *)
  | Sift.V_unit -> Sift.decode c Bson.Null
  | _ -> Error [ Sift.err [] "form codec must be a record (or Sift.unit, for a form with no fields)" ]

(* The inverse of [parse_assoc]: a typed value as the [(key, value)] pairs a form would submit for it —
   through the codec's own encoding, so an enum is its wire slug, a number its digits, a ticked box
   ["true"] (an unticked one sends nothing), a list repeated keys, a nested record dotted keys. *)
let wire_pairs (c : 'a Sift.t) (v : 'a) : (string * string) list =
  let scalar = Fennec_fur_handler.Action.scalar in
  let rec pairs key (b : Bson.t) =
    match b with
    | Bson.Document kvs -> List.concat_map (fun (k, b) -> pairs (if key = "" then k else key ^ "." ^ k) b) kvs
    | Bson.Array xs -> List.filter_map (fun x -> Option.map (fun s -> (key, s)) (scalar x)) xs
    | b -> ( match scalar b with Some s -> [ (key, s) ] | None -> [])
  in
  pairs "" (Sift.to_bson c v)

type round = { n : int; ratio : float; tags : string list; on : bool; note : string option }

let%fixture round_codec () =
  Sift.(
    record (fun n ratio tags on note -> { n; ratio; tags; on; note })
    |> field (req "n" int) (fun r -> r.n)
    |> field (req "ratio" float) (fun r -> r.ratio)
    |> field (opt_list "tags" string) (fun r -> r.tags)
    |> field (dft "on" bool false) (fun r -> r.on)
    |> field (opt "note" string) (fun r -> r.note)
    |> seal)

let%test "wire_pairs is what a form would submit: numbers as digits, a ticked box, repeated list keys" =
  wire_pairs (round_codec ()) { n = 3; ratio = 0.25; tags = [ "a"; "b" ]; on = true; note = None }
  = [ ("n", "3"); ("ratio", "0.25"); ("tags", "a"); ("tags", "b"); ("on", "true") ]

let%prop "parse_assoc reads back exactly what wire_pairs writes" =
  Hunt_prop.(
    forall
      Gen.(
        let word = string_size ~gen:printable (0 -- 8) in
        tup4 (pair int float) (list_size (0 -- 4) word) bool (option word))
      (fun ((n, ratio), tags, on, note) ->
        let ratio = if Float.is_nan ratio then 0. else ratio in
        let note = match note with Some s when String.trim s = "" -> None | x -> x (* a blank input is no value *) in
        let r = { n; ratio; tags; on; note } in
        parse_assoc (round_codec ()) (wire_pairs (round_codec ()) r) = Ok r))

(* A browser sends a line break as two characters, and counts one: in a textarea's [maxlength], in its value, on a live page. *)
let line_breaks text =
  if not (String.contains text '\r') then text
  else begin
    let b = Buffer.create (String.length text) in
    String.iteri (fun i c -> if not (c = '\r' && i + 1 < String.length text && text.[i + 1] = '\n') then Buffer.add_char b c) text;
    Buffer.contents b
  end

(* where to read the submitted pairs from *)
type source = Body | Query

(* [read codec conn] coerces the request body (a POSTed form) — or the query string with [~from:Query]
   — into [codec]'s type and validates it. [~inject] supplies server-controlled fields (id, owner,
   timestamps) that OVERRIDE any client-submitted value for the same key (mass-assignment safety);
   [~ignore] drops named keys from the user input entirely. *)
let read ?(from = Body) ?(inject = []) ?(ignore = []) (c : 'a Sift.t) (conn : Conn.t) : ('a, Sift.error list) result =
  let body = match from with Body -> Conn.body_params conn | Query -> Conn.query_params conn in
  let body =
    List.filter_map (fun (k, v) -> if List.mem k ignore || List.mem_assoc k inject then None else Some (k, line_breaks v)) body
  in
  parse_assoc c (inject @ body)

(* the error messages attached to ONE field (by wire name) — for inline feedback when re-rendering *)
let field_errors (f : _ Sift.field) (errs : Sift.error list) : string list =
  let n = Sift.field_name f in
  List.filter_map (fun (e : Sift.error) -> match e.path with x :: _ when x = n -> Some e.msg | _ -> None) errs

(* what the user just submitted for [name] — repopulate an input when re-rendering *)
let submitted (conn : Conn.t) (name : string) : string = line_breaks (Option.value ~default:"" (Conn.body_param conn name))

(* The canonical validation-error summary (zod's flatten / Ecto's traverse_errors shape): top-level
   (path-less) messages separated from per-field messages keyed by wire name, first-seen order kept. *)
type error_summary = { form_errors : string list; field_errors : (string * string list) list }

let summary (errs : Sift.error list) : error_summary =
  let form_errors = List.filter_map (fun (e : Sift.error) -> match e.path with [] -> Some e.msg | _ -> None) errs in
  let pairs = List.filter_map (fun (e : Sift.error) -> match e.path with f :: _ -> Some (f, e.msg) | [] -> None) errs in
  let rec group acc = function
    | [] -> acc
    | (f, m) :: rest ->
        let acc = if List.mem_assoc f acc then List.map (fun (k, v) -> if k = f then (k, v @ [ m ]) else (k, v)) acc else acc @ [ (f, [ m ]) ] in
        group acc rest
  in
  { form_errors; field_errors = group [] pairs }

(* ─────────────── form-handler view-state + outcome (server-rendered handler vocabulary) ─────────────── *)

(* The per-render context threaded into a form handler's [view]: the live conn (CSRF token + the raw
   submitted values, to repopulate inputs), the flash from a prior redirect, and the validation errors
   from a failed [read]. [view] only READS it — a plain value, so it is concurrency-safe (no globals,
   unlike the still-racy Head). The ppx builds it in the generated get/post; userland never does. *)
type ctx = { conn : Conn.t; flash : string option; alert : string option; errors : Sift.error list; stored : (string * string) list }

let ctx ~conn ~flash ?alert ~errors () = { conn; flash; alert; errors; stored = [] }

(* an edit form's stored record, as the pairs its inputs start from *)
let prefill (c : ctx) (codec : 'a Sift.t) (v : 'a) : ctx = { c with stored = wire_pairs codec v }

(* the flash banner — the notice, and the alert as an error (role="alert") — empty without a message,
   so it is harmless to always place near the form top *)
let flash (c : ctx) : Fur.vnode =
  let line cls attrs = function Some m -> [ Fur.h "p" (Fur.attr "class" cls :: attrs) [ Fur.text m ] ] | None -> [] in
  Fur.frag (line "flash" [] c.flash @ line "flash alert" [ Fur.attr "role" "alert" ] c.alert)

(* this form's CSRF hidden field (token from the conn; empty without the Csrf paw) *)
let csrf (c : ctx) : Fur.vnode = Handler.csrf_field c.conn

(* is this render answering the form's own POST (a re-render after a refused submit)? *)
let posted (c : ctx) = Conn.meth c.conn = Paw.Http.POST

(* what an input shows: after a POST exactly what was submitted (a cleared field stays cleared);
   before it, [initial] — the stored value of an edit form *)
let value ?initial (c : ctx) (name : string) : string =
  if posted c then submitted c.conn name
  else match initial with Some s -> s | None -> Option.value ~default:"" (List.assoc_opt name c.stored)

(* a checkbox: after a POST whether it was ticked (an unticked box sends nothing); before it, [initial] *)
let checked ?initial (c : ctx) (name : string) : bool =
  if posted c then (match Conn.body_param c.conn name with Some v -> v <> "" | None -> false)
  else match initial with Some b -> b | None -> List.mem_assoc name c.stored

(* every stored value of a multi-valued field (checkbox group, multi-select), the same way *)
let values (c : ctx) (name : string) : string list =
  let of_ pairs = List.filter_map (fun (k, v) -> if k = name then Some v else None) pairs in
  if posted c then of_ (Conn.body_params c.conn) else of_ c.stored

(* the inline validation error(s) for ONE field by wire name (empty when it validated) — same path-head
   match as {!field_errors}/{!summary}, but keyed by the plain wire string the [view] writes. *)
(* the fields this render placed an error slot for — so {!unshown} can find the errors with nowhere to go *)
let placed : string list ref Fur.Per_render.key = Fur.Per_render.key ()

let error (c : ctx) (name : string) : Fur.vnode =
  let p = Fur.Per_render.get_or placed (fun () -> ref []) in
  p := name :: !p;
  match
    List.filter_map (fun (e : Sift.error) -> match e.path with x :: _ when x = name -> Some e.msg | _ -> None) c.errors
  with
  | [] -> Fur.frag []
  | msgs -> Fur.h "ul" [ Fur.attr "class" "errors" ] (List.map (fun m -> Fur.h "li" [] [ Fur.text m ]) msgs)

(* The errors this render had no slot for: a field the page never called {!error} for (a rep's form has
   no owner picker, yet the model asked for an owner), or the form as a whole. Read AFTER the view
   rendered — a component places its slots as it renders. *)
let unshown (c : ctx) : Sift.error list =
  let p = match Fur.Per_render.get placed with Some p -> !p | None -> [] in
  List.filter (fun (e : Sift.error) -> match e.path with x :: _ -> not (List.mem x p) | [] -> true) c.errors

(* the 422 re-render of a form handler: [view] over the errors, and every error the page had no slot for
   listed above it — a refusal is never silent *)
let again_html ?styles ?template (conn : Conn.t) (errors : Sift.error list) (view : ctx -> Fur.vnode) : Conn.t =
  let c = ctx ~conn ~flash:None ~errors () in
  let lead () =
    match unshown c with
    | [] -> Fur.frag []
    | errs ->
      Fur.h "ul"
        [ Fur.attr "class" "errors form-errors"; Fur.attr "role" "alert" ]
        (List.map
           (fun (e : Sift.error) ->
             Fur.h "li" [] [ Fur.text (match e.path with [] -> e.msg | path -> String.concat "." path ^ ": " ^ e.msg) ])
           errs)
  in
  Handler.html ~status:422 ?styles ?template ~lead conn (view c)

(* What a form handler's [submit] returns — the framework renders it. The author chooses per case, so
   re-rendering HTML (error states, awaiting data corrections) is first-class, not a fixed branch:
   re-show the form with errors (input preserved), post-redirect-get, or an arbitrary result page. *)
type outcome =
  | Again of Sift.error list  (** re-render [view] with these field errors, 422 — codec-invalid input auto-does this *)
  | Redirect of { url : string; flash : string option; alert : string option }  (** post-redirect-get *)
  | Page of Fur.vnode  (** render an arbitrary result page (200) *)

let again (fields : (string * string) list) : outcome = Again (List.map (fun (f, m) -> Sift.err [ f ] m) fields)

let submitting (f : unit -> outcome) : outcome =
  match f () with
  | o -> o
  | exception Fur.Invalid { field; reason } -> Again [ Sift.err (Option.to_list field) reason ]
  | exception Sift.Invalid errors -> Again errors
  | exception Fur.Forbidden reason -> Again [ Sift.err [] reason ]

let%test "a refused submit is the form again, the reason on its field or above the form" =
  (match submitting (fun () -> raise (Fur.Invalid { field = Some "name"; reason = "Give it a name" })) with
   | Again [ e ] -> e.Sift.path = [ "name" ] && e.Sift.msg = "Give it a name"
   | _ -> false)
  && (match submitting (fun () -> raise (Fur.Forbidden "Upgrade first")) with
     | Again [ e ] -> e.Sift.path = [] && e.Sift.msg = "Upgrade first"
     | _ -> false)
  && (match submitting (fun () -> Page (Fur.text "done")) with Page _ -> true | _ -> false)
  && (try ignore (submitting (fun () -> raise Fur.Missing)); false with Fur.Missing -> true)
  (* a collection write the model refuses: each violation back on its field *)
  && (match submitting (fun () -> raise (Sift.Invalid [ Sift.err [ "title" ] "is required"; Sift.err [ "status" ] "must be one of …" ])) with
     | Again [ a; b ] -> a.Sift.path = [ "title" ] && b.Sift.path = [ "status" ]
     | _ -> false)
let serve ?styles ?template ?(missing = Handler.missing_view) ~codec ~view ~submit conn =
  Handler.scope conn @@ fun () ->
  let html ?status shown = Handler.html ?status ?styles ?template conn shown in
  let again errors = again_html ?styles ?template conn errors view in
  let post () =
    match read codec conn with
    | Error errors -> again errors
    | Ok value -> (
      match submitting (fun () -> submit conn value) with
      | Again errors -> again errors
      | Redirect { url; flash; alert } -> Handler.redirect conn url ?flash ?alert
      | Page shown -> html shown)
  in
  (* the message that every page reads: taken out of the session as this page renders *)
  let get () = let flash = Fur.flash () in html (view (ctx ~conn ~flash ?alert:(Fur.alert ()) ~errors:[] ())) in
  (* a record that isn't there, or isn't there for this caller, whether the view says so or the workflow behind a submit *)
  try if Conn.meth conn = Paw.Http.POST then post () else get () with Handler.Missing -> html ~status:404 (missing ())

let redirect ?flash ?alert (url : string) : outcome = Redirect { url; flash; alert }

(* ---- the actions of a file, [let%action] ---- *)

(* one field by its codec, read as a form is *)
let one codec pairs name =
  let form = Sift.(record Fun.id |> field (req name codec) Fun.id |> seal) in
  parse_assoc form (List.filter (fun (key, _) -> key = name) pairs)

let part codec conn name =
  match one codec (Conn.query_params conn) name with
  | Ok value -> value
  (* a link leaves out what is empty *)
  | Error _ -> ( match one codec [ (name, "") ] name with Ok value when Conn.query_params conn |> List.mem_assoc name |> not -> value | _ -> raise Handler.Missing)

let given = function Ok value -> value | Error errors -> raise (Sift.Invalid errors)
let field codec conn name = given (one codec (List.map (fun (key, text) -> (key, line_breaks text)) (Conn.body_params conn)) name)
let whole codec conn = given (read codec conn)

(* The page that somebody comes from, with its [?page=2], as long as it is the one that this action belongs to. *)
let page_of conn =
  let path = Conn.path conn in
  match Conn.req_header conn "referer" with
  | None -> path
  | Some url -> (
    let after = match String.index_opt url '/' with
      | Some i when i + 1 < String.length url && url.[i + 1] = '/' -> String.index_from_opt url (i + 2) '/'
      | at -> at
    in
    match after with
    | None -> path
    | Some i -> (
      let target = String.sub url i (String.length url - i) in
      let target = List.hd (String.split_on_char '#' target) in
      match String.index_opt target '?' with
      | Some q when String.sub target 0 q = path && not (List.mem_assoc Fennec_fur_handler.Action.key (Fur.Url.parse (String.sub target (q + 1) (String.length target - q - 1)))) -> target
      | _ -> path))

let acting ?styles ?template ?(missing = Handler.missing_view) ~actions serve conn =
  match List.assoc_opt Fennec_fur_handler.Action.key (Conn.query_params conn) with
  | Some name when Conn.meth conn = Paw.Http.POST -> (
    Handler.scope conn @@ fun () ->
    let not_there () = Handler.html ~status:404 ?styles ?template conn (missing ()) in
    match List.assoc_opt name actions with
    | None -> not_there ()
    | Some act -> (
      let back ?flash ?alert () = Handler.redirect conn (page_of conn) ?flash ?alert in
      match submitting (fun () -> Conn.with_current conn (fun () -> act conn)) with
      | Redirect { url = ""; flash; alert } -> back ?flash ?alert ()
      | Redirect { url; flash; alert } -> Handler.redirect conn url ?flash ?alert
      | Page shown -> Handler.html ?styles ?template conn shown
      | Again errors -> back ~alert:(String.concat ". " (List.map (fun (e : Sift.error) -> e.msg) errors)) ()
      | exception Handler.Missing -> not_there ()))
  | _ -> serve conn

let stay ?flash ?alert () : outcome = Redirect { url = ""; flash; alert }

type%fixture role = Lead | Scout
let%fixture role_codec () = Sift.enum [ ("lead", Lead); ("scout", Scout) ]

(* a page with two actions, asked with a session *)
let%fixture asked ?(meth = Paw.Http.POST) ?(body = "") ?referer target =
  let did = ref [] in
  let actions =
    [
      ("remove", fun conn -> did := [ "removed " ^ part Sift.string conn "user" ]; stay ~flash:"Removed" ());
      ("role", fun conn -> did := [ (match field (role_codec ()) conn "role" with Lead -> "lead" | Scout -> "scout") ]; redirect "/done");
      ("page", fun conn -> did := [ string_of_int (part Sift.int conn "n") ]; stay ());
      ("refused", fun _ -> raise (Fur.Forbidden "Upgrade first"));
      ("gone", fun _ -> raise Fur.Missing);
    ]
  in
  let headers = ("content-type", "application/x-www-form-urlencoded") :: (match referer with Some r -> [ ("referer", r) ] | None -> []) in
  let path, query = match String.index_opt target '?' with Some i -> (String.sub target 0 i, String.sub target (i + 1) (String.length target - i - 1)) | None -> (target, "") in
  let conn = Conn.make (Paw.Http.make_request ~meth ~path ~query_string:query ~headers ~body ()) in
  let answer = acting ~actions (fun conn -> Conn.text conn "the page") (Paw.Session.make () conn) in
  match Conn.resp answer with
  | Some r -> (r.Paw.Http.status, Option.value (List.assoc_opt "location" (List.map (fun (k, v) -> (String.lowercase_ascii k, v)) r.headers)) ~default:"", !did)
  | None -> (0, "", !did)

let%test "a button runs its own action, and leads back to where it stands" =
  asked "/team/1?do=remove&user=u1" = (303, "/team/1", [ "removed u1" ])
  && asked "/team/1?do=remove&user=u1" ~referer:"https://x.org/team/1?page=2#top" = (303, "/team/1?page=2", [ "removed u1" ])
  && asked "/team/1?do=role" ~body:"role=lead" = (303, "/done", [ "lead" ])

let%test "another page, or an action, is nothing to go back to" =
  List.for_all
    (fun referer -> asked "/team/1?do=remove&user=u1" ~referer = (303, "/team/1", [ "removed u1" ]))
    [ "https://x.org/other?page=2"; "https://x.org/team/1?do=remove&user=u2"; "https://x.org"; "nonsense"; "" ]

let%test "what no page has written is not there, and does nothing" =
  List.for_all (fun target -> asked target = (404, "", [])) [ "/team/1?do=other"; "/team/1?do=page&n=many"; "/team/1?do=page"; "/team/1?do=gone" ]

let%test "a refusal leads back and is said there" =
  asked "/team/1?do=refused" = (303, "/team/1", []) && asked "/team/1?do=role" ~body:"role=king" = (303, "/team/1", []) && asked "/team/1?do=role" = (303, "/team/1", [])

let%test "looking at a link does nothing, and a form without one is the page's own" =
  asked ~meth:Paw.Http.GET "/team/1?do=remove&user=u1" = (200, "", []) && asked "/team/1" = (200, "", [])
let page (v : Fur.vnode) : outcome = Page v

module H = Paw.Http

let%test "read: Sift.unit is the codec of a form with no fields (an upload, a confirm button)" =
  parse_assoc Sift.unit [] = Ok () && parse_assoc Sift.unit [ ("_csrf", "t"); ("action", "go") ] = Ok ()

let%test "a line break is one character, as the textarea with its maxlength has it" =
  let note = Sift.(record Fun.id |> field (req "note" (max_len 3 string)) Fun.id |> seal) in
  let c = Conn.make (H.make_request ~meth:H.POST ~path:"/" ~headers:[ ("content-type", "application/x-www-form-urlencoded") ] ~body:"note=a%0D%0Ab" ()) in
  read note c = Ok "a\nb" && submitted c "note" = "a\nb" && Conn.body_param c "note" = Some "a\r\nb"

let%test "summary groups errors by field and separates form-level ones" =
  let s = summary [ Sift.err [] "form bad"; Sift.err [ "email" ] "is required"; Sift.err [ "email" ] "is invalid"; Sift.err [ "age" ] "too small" ] in
  s.form_errors = [ "form bad" ] && s.field_errors = [ ("email", [ "is required"; "is invalid" ]); ("age", [ "too small" ]) ]

let%test "again/redirect/page carry their payload at the right path" =
  (match again [ ("name", "taken") ] with Again [ e ] -> e.Sift.path = [ "name" ] && e.Sift.msg = "taken" | _ -> false)
  && (match redirect "/x" ~flash:"hi" with Redirect { url = "/x"; flash = Some "hi"; alert = None } -> true | _ -> false)
  && (match redirect "/x" ~alert:"no" with Redirect { alert = Some "no"; flash = None; _ } -> true | _ -> false)
  && (match page (Fur.h "p" [] [ Fur.text "ok" ]) with Page _ -> true | _ -> false)

let%test "value repopulates an input from the submitted body (awaiting corrections)" =
  let c =
    Conn.make
      (H.make_request ~meth:H.POST ~path:"/x" ~headers:[ ("content-type", "application/x-www-form-urlencoded") ]
         ~body:"name=Ada" ())
  in
  value (ctx ~conn:c ~flash:None ~errors:[] ()) "name" = "Ada"

let%test "an edit form shows the stored value first, then exactly what was submitted — a cleared field stays cleared" =
  let form meth body =
    ctx ~flash:None ~errors:[]
      ~conn:(Conn.make (H.make_request ~meth ~path:"/x" ~headers:[ ("content-type", "application/x-www-form-urlencoded") ] ~body ())) ()
  in
  let fresh = form H.GET "" and cleared = form H.POST "name=&remote=1" and unticked = form H.POST "name=Ada" in
  value ~initial:"Den" fresh "name" = "Den" && value ~initial:"Den" cleared "name" = ""
  && checked ~initial:true fresh "remote" && checked cleared "remote"
  && (not (checked ~initial:true unticked "remote")) && posted cleared && not (posted fresh)

(* ── form-handler view-state + outcome ── *)
let%fixture has hay needle =
  let nh = String.length hay and nn = String.length needle in
  let rec go i = if i + nn > nh then false else if String.sub hay i nn = needle then true else go (i + 1) in
  nn = 0 || go 0

let%test "flash renders a banner when set, empty when not; error keys by field name" =
  let c0 = Conn.make (H.make_request ~meth:H.GET ~path:"/" ()) in
  let fa = ctx ~conn:c0 ~flash:(Some "saved!") ~errors:[] () in
  let fe = ctx ~conn:c0 ~flash:None ~errors:[ Sift.err [ "name" ] "must not be empty" ] () in
  let fw = ctx ~conn:c0 ~flash:None ~alert:"Not possible" ~errors:[] () in
  has (Fur.to_html (flash fa)) "saved!"
  && has (Fur.to_html (flash fw)) {|class="flash alert" role="alert">Not possible|}
  && Fur.to_html (flash fe) = ""
  && has (Fur.to_html (error fe "name")) "must not be empty"
  && Fur.to_html (error fe "other") = ""

let%test "a refusal is never silent: an error the page has no slot for is listed above it" =
  let post () = Conn.make (H.make_request ~meth:H.POST ~path:"/new" ()) in
  let errs = [ Sift.err [ "name" ] "A den needs a name"; Sift.err [ "owner" ] "missing" ] in
  let body conn = match Conn.resp conn with Some r -> r.H.body | None -> "" in
  let status conn = match Conn.resp conn with Some r -> r.H.status | None -> 0 in
  (* a view (as a component: its slots are placed while it renders) showing only the name *)
  let only_name f = Fur.h "form" [] [ Fur.comp ~cid:"only-name" (fun () () -> error f "name") ] in
  let both f = Fur.h "form" [] [ error f "name"; error f "owner" ] in
  let a = let c = post () in Handler.scope c (fun () -> again_html c errs only_name) in
  let b = let c = post () in Handler.scope c (fun () -> again_html c errs both) in
  status a = 422
  && has (body a) {|role="alert"><li>owner: missing</li></ul>|}
  && (not (has (body a) "<li>name: "))
  && has (body a) "A den needs a name"
  && not (has (body b) "form-errors")

type signup = { email : string; age : int; tags : string list; subscribe : bool }

let%fixture signup_codec () =
  Sift.(
    seal
      (record (fun email age tags subscribe -> { email; age; tags; subscribe })
      |> field (req "email" (email string)) (fun t -> t.email)
      |> field (req "age" (min_i 18 int)) (fun t -> t.age)
      |> field (opt_list "tags" (non_empty string)) (fun t -> t.tags)
      |> field (req "subscribe" bool) (fun t -> t.subscribe)))

let%test "read/parse_assoc: valid form coerces strings to typed values" =
  match parse_assoc (signup_codec ()) [ ("email", "a@b.com"); ("age", "30"); ("tags", "x"); ("tags", "y"); ("subscribe", "on") ] with
  | Ok s -> s.email = "a@b.com" && s.age = 30 && s.tags = [ "x"; "y" ] && s.subscribe = true
  | Error _ -> false

let%test "read ~inject overrides a client-submitted value (mass-assignment safety)" =
  let conn =
    Conn.make (H.make_request ~meth:H.POST ~path:"/x" ~headers:[ ("content-type", "application/x-www-form-urlencoded") ] ~body:"email=a@b.com&age=30&subscribe=on&age=999" ())
  in
  match read (signup_codec ()) conn ~inject:[ ("age", "21") ] with Ok s -> s.age = 21 | Error _ -> false

let%fixture f_email () = Sift.(req "email" (email string))

let%test "read: an absent checkbox reads as false; missing required reports by name" =
  (match parse_assoc (signup_codec ()) [ ("email", "a@b.com"); ("age", "30") ] with Ok s -> not s.subscribe && s.tags = [] | Error _ -> false)
  && (match parse_assoc (signup_codec ()) [ ("age", "30"); ("subscribe", "on") ] with Error errs -> field_errors (f_email ()) errs <> [] | Ok _ -> false)

let%fixture f_age () = Sift.(req "age" (min_i 18 int))

let%test "read: a non-numeric int is a per-field coercion error; refinements fire" =
  (match parse_assoc (signup_codec ()) [ ("email", "a@b.com"); ("age", "abc"); ("subscribe", "on") ] with
   | Error errs -> field_errors (f_age ()) errs = [ "must be a number" ]
   | Ok _ -> false)
  && (match parse_assoc (signup_codec ()) [ ("email", "nope"); ("age", "10"); ("subscribe", "on") ] with
     | Error errs -> field_errors (f_email ()) errs <> [] && field_errors (f_age ()) errs <> []
     | Ok _ -> false)

type addr = { city : string; zip : string }
type person = { who : string; home : addr }

let%fixture addr_codec () = Sift.(seal (record (fun city zip -> { city; zip }) |> field (req "city" (non_empty string)) (fun a -> a.city) |> field (req "zip" string) (fun a -> a.zip)))
let%fixture person_codec () = Sift.(seal (record (fun who home -> { who; home }) |> field (req "who" (non_empty string)) (fun p -> p.who) |> field (req "home" (addr_codec ())) (fun p -> p.home)))

let%test "read: dotted keys populate an embedded record; a missing nested field errors at its path" =
  (match parse_assoc (person_codec ()) [ ("who", "Ada"); ("home.city", "London"); ("home.zip", "NW1") ] with
   | Ok p -> p.who = "Ada" && p.home.city = "London" && p.home.zip = "NW1"
   | Error _ -> false)
  && match parse_assoc (person_codec ()) [ ("who", "Ada"); ("home.zip", "NW1") ] with
     | Error errs -> List.exists (fun (e : Sift.error) -> e.path = [ "home"; "city" ]) errs
     | Ok _ -> false
