(* Content negotiation + JSON output, so ONE resource action can serve a browser (HTML) and an API
   client (JSON) off the same handler. JSON is encoded straight from the Sift model (its total
   [enc]), so the wire shape matches the DB + form shape — no separate serializer. *)

module Conn = Paw.Conn
module Bson_json = Fennec_mongo_bson_json.Bson_json

(* Does the client prefer JSON? Walks the Accept header in order (ignoring q-weights — the common
   ordering is decisive): the first entry that is application/json wins JSON; the first text/html,
   */*, or xhtml wins HTML. Default HTML (the browser case, and no Accept header). *)
let prefers_json (conn : Conn.t) : bool =
  match Conn.req_header conn "accept" with
  | None -> false
  | Some a ->
      let entries =
        String.split_on_char ',' a
        |> List.map (fun s ->
               let s = String.trim s in
               let s = match String.index_opt s ';' with Some i -> String.sub s 0 i | None -> s in
               String.lowercase_ascii (String.trim s))
      in
      let rec decide = function
        | [] -> false
        | "application/json" :: _ -> true
        | ("text/html" | "*/*" | "application/xhtml+xml") :: _ -> false
        | _ :: rest -> decide rest
      in
      decide entries

(* answer with a raw BSON value as JSON — the RELAXED dialect (plain numbers), the same dialect
   [model] emits; the canonical wrapped forms are the DRIVER's wire format, never an API response *)
let bson ?(status = 200) (conn : Conn.t) (b : Bson.t) : Conn.t = Conn.json ~status conn (Bson_json.to_relaxed_string b)

(* answer with ONE model value as native relaxed JSON (straight from the codec, no Bson tree) *)
let model ?(status = 200) (conn : Conn.t) (c : 'a Sift.t) (v : 'a) : Conn.t = Conn.json ~status conn (Sift.encode_json c v)

(* answer with a LIST of model values as a native JSON array *)
let models ?(status = 200) (conn : Conn.t) (c : 'a Sift.t) (vs : 'a list) : Conn.t =
  Conn.json ~status conn ("[" ^ String.concat "," (List.map (Sift.encode_json c) vs) ^ "]")

(* Answer ONE application error in the SAME envelope the framework funnel speaks —
   [{"error","status"}], exactly what [Paw.Server.json_on_error] renders for a 404/405/500 — so a
   consumer branches on ONE format no matter who produced the error, a route or the framework.
   [headers] carries the error's protocol side-band (WWW-Authenticate, Retry-After, Allow, …).
   The shape agreement is locked by a test below. *)
let error ?(headers = []) ~status (conn : Conn.t) (msg : string) : Conn.t =
  Conn.json ~status ~headers conn (Bson_json.to_relaxed_string (Bson.doc [ ("error", Bson.str msg); ("status", Bson.int status) ]))

(* the per-field detail — the canonical {!Form.summary} shape:
   [{ form_errors: [..], field_errors: { field: [..] } }] (zod's flatten) *)
let error_envelope (errs : Sift.error list) : Bson.t =
  let s = Form.summary errs in
  Bson.doc
    [ ("form_errors", Bson.array (List.map Bson.str s.form_errors));
      ("field_errors", Bson.doc (List.map (fun (f, ms) -> (f, Bson.array (List.map Bson.str ms))) s.field_errors)) ]

(* answer validation failures (422 by default): the ONE envelope above, extended with the canonical
   per-field detail — so "invalid input" reads like every other error AND names the fields *)
let errors ?(status = 422) (conn : Conn.t) (errs : Sift.error list) : Conn.t =
  let detail = match error_envelope errs with Bson.Document fields -> fields | _ -> [] in
  bson ~status conn (Bson.doc (("error", Bson.str "validation failed") :: ("status", Bson.int status) :: detail))

(* A typed handler outcome (ASP.NET TypedResults / a return-type union). Map it to a JSON response
   with the right status via {!api} — a JSON-API handler returns one of these instead of hand-building
   the Conn, so status codes stay consistent. *)
type 'a outcome =
  | Ok_ of 'a (* 200 + the value *)
  | Created of 'a (* 201 + the value *)
  | No_content (* 204 *)
  | Not_found (* 404 *)
  | Invalid of Sift.error list (* 422 + the error envelope *)
  | Redirect of string (* 303 to a location *)

let api (conn : Conn.t) (c : 'a Sift.t) (o : 'a outcome) : Conn.t =
  match o with
  | Ok_ v -> model conn c v
  | Created v -> model ~status:201 conn c v
  | No_content -> Conn.text ~status:204 conn ""
  | Not_found -> bson ~status:404 conn (Bson.doc [ ("error", Bson.str "not found") ])
  | Invalid errs -> errors conn errs
  | Redirect loc -> Conn.redirect ~status:303 conn loc

(* ──────────────────────────── tests ──────────────────────────── *)

module H = Paw.Http

let conn_with_accept a = Conn.make (H.make_request ~meth:H.GET ~path:"/x" ~headers:[ ("accept", a) ] ())

let%test "prefers_json honors Accept ordering; defaults to HTML" =
  prefers_json (conn_with_accept "application/json")
  && prefers_json (conn_with_accept "application/json, text/html")
  && (not (prefers_json (conn_with_accept "text/html,application/json")))
  && (not (prefers_json (conn_with_accept "text/html,application/xhtml+xml,*/*")))
  && not (prefers_json (Conn.make (H.make_request ~meth:H.GET ~path:"/x" ())))

let contains hay needle =
  let nh = String.length hay and nn = String.length needle in
  let rec go i = if i + nn > nh then false else if String.sub hay i nn = needle then true else go (i + 1) in
  nn = 0 || go 0

let%test "error envelope uses the canonical form_errors/field_errors shape" =
  let b = error_envelope [ Sift.err [] "form is invalid"; Sift.err [ "email" ] "is required" ] in
  let s = Bson_json.to_string b in
  contains s "form_errors" && contains s "form is invalid" && contains s "field_errors" && contains s "email"
  && contains s "is required"

type doc = { id : string }

let doc_codec = Sift.(seal (record (fun id -> { id }) |> field (req "id" string) (fun d -> d.id)))
let conn () = Conn.make (H.make_request ~meth:H.GET ~path:"/x" ())

let%test "api maps typed outcomes to the right status codes" =
  let st o = (Option.get (Conn.resp (api (conn ()) doc_codec o))).H.status in
  st (Ok_ { id = "a" }) = 200 && st (Created { id = "a" }) = 201 && st No_content = 204
  && st Not_found = 404 && st (Invalid [ Sift.err [ "id" ] "is required" ]) = 422 && st (Redirect "/here") = 303

let%test "error speaks the EXACT envelope the framework funnel does (shape-locked)" =
  (* Respond.error and Paw.Server.json_on_error must render byte-identical bodies for the same
     error — one format for a consumer, no matter who produced it *)
  let ours = (Option.get (Conn.resp (error ~status:404 (conn ()) "Not Found"))).H.body in
  let funnel = (Paw.Server.json_on_error (Paw.Server.No_route (H.make_request ~meth:H.GET ~path:"/x" ()))).H.body in
  ours = funnel

let%test "error carries extra headers (the protocol side-band) and escapes the message" =
  let c = error ~status:429 ~headers:[ ("retry-after", "2") ] (conn ()) {|too "fast"|} in
  let r = Option.get (Conn.resp c) in
  r.H.status = 429
  && List.exists (fun (k, v) -> String.lowercase_ascii k = "retry-after" && v = "2") r.H.headers
  && contains r.H.body {|\"fast\"|}

let%test "errors: the one envelope PLUS the field detail (error/status always present)" =
  let c = errors (conn ()) [ Sift.err [ "email" ] "is required" ] in
  let r = Option.get (Conn.resp c) in
  r.H.status = 422
  && contains r.H.body {|"error":"validation failed"|}
  && contains r.H.body {|"status":422|}
  && contains r.H.body {|"field_errors"|} && contains r.H.body "email"
