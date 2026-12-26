(* The DDP message model and its JSON codec. One variant per `msg` type from the spec
   (DATAFLOW.md §2), encoded to / decoded from Json.t (and strings). Absent optional fields are
   omitted on encode and tolerated on decode, matching the wire. EJSON fields/params go through the
   Ejson codec. Pure -> native + JS. *)

type error = {
  code : string;
  reason : string option;
  message : string option;
  error_type : string; (* "Meteor.Error" *)
}

type t =
  (* handshake *)
  | Connect of { session : string option; version : string; support : string list }
  | Connected of { session : string }
  | User of { id : string option }
      (* v2 extension: the connection's authenticated user (pushed on connect + on change) — drives
         the client's transparent cache purge on identity change; stock clients ignore it *)
  | Failed of { version : string }
  (* heartbeat *)
  | Ping of { id : string option }
  | Pong of { id : string option }
  (* pub/sub *)
  | Sub of {
      id : string;
      name : string;
      params : Bson.t list;
      have : (string * (string * string) list) list option;
          (* v2 delta resync: what the client already holds, per collection (id -> field hash) —
             the server skips matching docs and sends explicit removed for dead ones *)
    }
  | Unsub of { id : string }
  | Nosub of { id : string; error : error option }
  (* [sub] is our extended-mode tag (the contributing sub id); None in standard DDP. Meteor parsers
     ignore unknown fields, so emitting it stays compatible. *)
  | Added of { collection : string; id : string; fields : (string * Bson.t) list; sub : string option }
  | Changed of {
      collection : string;
      id : string;
      fields : (string * Bson.t) list;
      cleared : string list;
      sub : string option;
    }
  | Removed of { collection : string; id : string; sub : string option }
  | Ready of { subs : string list }
  | Again of { subs : string list }
      (* v2 extension: what these subscriptions may see has changed, and the server has stopped them; the client subscribes again
         and says what it has *)
  | Added_before of {
      collection : string;
      id : string;
      fields : (string * Bson.t) list;
      before : string option;
    }
  | Moved_before of { collection : string; id : string; before : string option }
  (* rpc *)
  | Method of { method_ : string; params : Bson.t list; id : string; random_seed : Bson.t option }
  | Result of { id : string; error : error option; result : Bson.t option }
  | Updated of { methods : string list }
  (* protocol-level error *)
  | Error_msg of { reason : string; offending : Json.t option }

(* ---- encode --------------------------------------------------------------- *)

(* What a field of a message holds. A document is written as it is, without a value of JSON in between ({!Ejson.write}). *)
type part = Json of Json.t | Value of Bson.t | Values of Bson.t list | Doc of (string * Bson.t) list

let s v = Some (Json (Json.String v))
let s_opt v = Option.bind v s
let strs xs = Json.List (List.map (fun x -> Json.String x) xs)
let doc = function [] -> None | fields -> Some (Doc fields)
let values = function [] -> None | values -> Some (Values values)
let before = function Some b -> s b | None -> Some (Json Json.Null)
let present parts = List.filter_map (fun (name, part) -> Option.map (fun part -> (name, part)) part) parts

let error_to_json (e : error) : Json.t =
  let text (name, v) = Option.map (fun v -> (name, Json.String v)) v in
  Json.Obj (List.filter_map text [ ("error", Some e.code); ("reason", e.reason); ("message", e.message); ("errorType", Some e.error_type) ])

let error_part e = Option.map (fun e -> Json (error_to_json e)) e

let understands_again = "fennec-again"

let have_part =
  Option.map (fun groups ->
      Json (Json.Obj (List.map (fun (coll, ids) -> (coll, Json.Obj (List.map (fun (i, h) -> (i, Json.String h)) ids))) groups)))

let parts (m : t) : (string * part) list =
  let msg name parts = present (("msg", s name) :: parts) in
  match m with
  | Connect { session; version; support } -> msg "connect" [ ("session", s_opt session); ("version", s version); ("support", Some (Json (strs support))) ]
  | Connected { session } -> msg "connected" [ ("session", s session) ]
  | User { id } -> msg "fennecUser" [ ("id", s_opt id) ]
  | Failed { version } -> msg "failed" [ ("version", s version) ]
  | Ping { id } -> msg "ping" [ ("id", s_opt id) ]
  | Pong { id } -> msg "pong" [ ("id", s_opt id) ]
  | Sub { id; name; params; have } -> msg "sub" [ ("id", s id); ("name", s name); ("params", values params); ("have", have_part have) ]
  | Again { subs } -> msg "fennecAgain" [ ("subs", Some (Json (strs subs))) ]
  | Unsub { id } -> msg "unsub" [ ("id", s id) ]
  | Nosub { id; error } -> msg "nosub" [ ("id", s id); ("error", error_part error) ]
  | Added { collection; id; fields; sub } -> msg "added" [ ("collection", s collection); ("id", s id); ("fields", doc fields); ("sub", s_opt sub) ]
  | Changed { collection; id; fields; cleared; sub } ->
      let cleared = if cleared = [] then None else Some (Json (strs cleared)) in
      msg "changed" [ ("collection", s collection); ("id", s id); ("fields", doc fields); ("cleared", cleared); ("sub", s_opt sub) ]
  | Removed { collection; id; sub } -> msg "removed" [ ("collection", s collection); ("id", s id); ("sub", s_opt sub) ]
  | Ready { subs } -> msg "ready" [ ("subs", Some (Json (strs subs))) ]
  | Added_before { collection; id; fields; before = b } ->
      msg "addedBefore" [ ("collection", s collection); ("id", s id); ("fields", doc fields); ("before", before b) ]
  | Moved_before { collection; id; before = b } -> msg "movedBefore" [ ("collection", s collection); ("id", s id); ("before", before b) ]
  | Method { method_; params; id; random_seed } ->
      msg "method" [ ("method", s method_); ("params", values params); ("id", s id); ("randomSeed", Option.map (fun v -> Value v) random_seed) ]
  | Result { id; error; result } -> msg "result" [ ("id", s id); ("error", error_part error); ("result", Option.map (fun v -> Value v) result) ]
  | Updated { methods } -> msg "updated" [ ("methods", Some (Json (strs methods))) ]
  | Error_msg { reason; offending } -> msg "error" [ ("reason", s reason); ("offendingMessage", Option.map (fun j -> Json j) offending) ]

let to_json (m : t) : Json.t =
  let of_part = function
    | Json j -> j
    | Value v -> Ejson.of_bson v
    | Values vs -> Json.List (List.map Ejson.of_bson vs)
    | Doc fields -> Ejson.doc_to_json fields
  in
  Json.Obj (List.map (fun (name, part) -> (name, of_part part)) (parts m))

let write_part buf = function
  | Json j -> Json.write buf j
  | Value v -> Ejson.write buf v
  | Values vs -> Json.write_list buf Ejson.write vs
  | Doc fields -> Ejson.write_doc buf fields

let encode (m : t) : string = Json.text (fun buf -> Json.write_object buf write_part (parts m))

(* ── straight into the text ── *)
let%fixture any_value () =
  let open Hunt_prop.Gen in
  let name = oneof [ oneof_list [ "$date"; "$type"; "$value"; "$binary"; "$escape"; "$oid"; ""; "a"; "ü" ]; string_size (int_bound 5) ] in
  let number = oneof [ float; map (fun n -> float_of_int n /. 100.) int; oneof_list [ nan; infinity; 0.1; 1e15; 1e300; -0. ] ] in
  let whole = oneof [ int; int_range (-1000) 1000; oneof_list [ min_int; max_int; 0 ] ] in
  let plain =
    oneof
      [
        oneof_list Bson.[ Null; Bool true; Bool false; Min_key; Max_key; Object_id "65f0c0ffee65f0c0ffee65f0"; Decimal128 "12.90"; Int64 9_007_199_254_740_993L ];
        map (fun n -> Bson.Int n) whole; map (fun f -> Bson.Float f) number; map (fun s -> Bson.String s) (string_size (int_bound 12));
        map (fun n -> Bson.Date (Int64.of_int n)) whole; map (fun s -> Bson.Symbol s) (string_size (int_bound 3));
      ]
  in
  let fields value = list_size (int_bound 4) (pair name value) in
  sized (fix (fun any size ->
      if size = 0 then plain
      else
        let part = any (size / 4) in
        oneof [ plain; map Bson.array (list_size (int_bound 4) part); map Bson.doc (fields part); map (fun scope -> Bson.Code_with_scope ("f()", scope)) (fields part) ]))

let%prop "what is written straight is what its value of JSON would be" =
  Hunt_prop.forall ~print:(fun v -> Json.to_string (Ejson.of_bson v)) (any_value ()) (fun v ->
      let same m = encode m = Json.to_string (to_json m) in
      Ejson.encode v = Json.to_string (Ejson.of_bson v)
      && same (Added { collection = "c"; id = "1"; fields = [ ("$date", v) ]; sub = Some "s" })
      && same (Changed { collection = "c"; id = "1"; fields = [ ("a", v); ("b", v); ("$c", v) ]; cleared = [ "d" ]; sub = None })
      && same (Method { method_ = "m"; params = [ v; v ]; id = "1"; random_seed = Some v })
      && same (Result { id = "1"; error = None; result = Some v }))

let%test "interop: encode produces exact Meteor wire bytes (V1 byte-identity, sub omitted when None)" =
  encode (Connect { session = None; version = "1"; support = [ "1" ] })
  = {|{"msg":"connect","version":"1","support":["1"]}|}
  && encode
       (Added { collection = "tasks"; id = "1"; fields = [ ("title", Bson.str "hi") ]; sub = None })
     = {|{"msg":"added","collection":"tasks","id":"1","fields":{"title":"hi"}}|}

(* ---- decode -------------------------------------------------------------- *)

exception Bad_message of string

let str_of = function Some (Json.String s) -> s | _ -> ""
let str_opt = function Some (Json.String s) -> Some s | _ -> None
let strs_of = function
  | Some (Json.List xs) -> List.filter_map Json.to_string_opt xs
  | _ -> []
let fields_of = function Some (Json.Obj _ as j) -> Ejson.json_to_doc j | _ -> []
let params_of = function Some (Json.List xs) -> List.map Ejson.to_bson xs | _ -> []
let before_of = function Some (Json.String b) -> Some b | _ -> None

(* DDP v1 says the error code is a string, but real Meteor sends a number (e.g. 404). Accept either
   so a real Meteor [nosub]/[result] decodes losslessly. *)
let code_of = function
  | Some (Json.String s) -> s
  | Some (Json.Number _ as n) -> Json.to_string n
  | _ -> ""

let error_of_json = function
  | Json.Obj _ as j ->
      Some
        {
          code = code_of (Json.member "error" j);
          reason = str_opt (Json.member "reason" j);
          message = str_opt (Json.member "message" j);
          error_type = (match str_opt (Json.member "errorType" j) with Some t -> t | None -> "Meteor.Error");
        }
  | _ -> None

let of_json (j : Json.t) : t =
  let m k = Json.member k j in
  match str_opt (m "msg") with
  | None -> raise (Bad_message "missing msg")
  | Some msg -> (
      match msg with
      | "connect" ->
          Connect { session = str_opt (m "session"); version = str_of (m "version");
                    support = strs_of (m "support") }
      | "connected" -> Connected { session = str_of (m "session") }
      | "fennecUser" -> User { id = str_opt (m "id") }
      | "fennecAgain" -> Again { subs = strs_of (m "subs") }
      | "failed" -> Failed { version = str_of (m "version") }
      | "ping" -> Ping { id = str_opt (m "id") }
      | "pong" -> Pong { id = str_opt (m "id") }
      | "sub" ->
          let have =
            match m "have" with
            | Some (Json.Obj groups) ->
                Some
                  (List.map
                     (fun (coll, v) ->
                       ( coll,
                         match v with
                         | Json.Obj ids ->
                             List.filter_map
                               (fun (i, h) -> match h with Json.String h -> Some (i, h) | _ -> None)
                               ids
                         | _ -> [] ))
                     groups)
            | _ -> None
          in
          Sub { id = str_of (m "id"); name = str_of (m "name"); params = params_of (m "params"); have }
      | "unsub" -> Unsub { id = str_of (m "id") }
      | "nosub" -> Nosub { id = str_of (m "id"); error = Option.bind (m "error") error_of_json }
      | "added" ->
          Added { collection = str_of (m "collection"); id = str_of (m "id");
                  fields = fields_of (m "fields"); sub = str_opt (m "sub") }
      | "changed" ->
          Changed { collection = str_of (m "collection"); id = str_of (m "id");
                    fields = fields_of (m "fields"); cleared = strs_of (m "cleared");
                    sub = str_opt (m "sub") }
      | "removed" ->
          Removed { collection = str_of (m "collection"); id = str_of (m "id"); sub = str_opt (m "sub") }
      | "ready" -> Ready { subs = strs_of (m "subs") }
      | "addedBefore" ->
          Added_before { collection = str_of (m "collection"); id = str_of (m "id");
                         fields = fields_of (m "fields"); before = before_of (m "before") }
      | "movedBefore" ->
          Moved_before { collection = str_of (m "collection"); id = str_of (m "id");
                         before = before_of (m "before") }
      | "method" ->
          Method { method_ = str_of (m "method"); params = params_of (m "params");
                   id = str_of (m "id"); random_seed = Option.map Ejson.to_bson (m "randomSeed") }
      | "result" ->
          Result { id = str_of (m "id"); error = Option.bind (m "error") error_of_json;
                   result = Option.map Ejson.to_bson (m "result") }
      | "updated" -> Updated { methods = strs_of (m "methods") }
      | "error" -> Error_msg { reason = str_of (m "reason"); offending = m "offendingMessage" }
      | other -> raise (Bad_message ("unknown msg: " ^ other)))

(* ---- string entry points ------------------------------------------------- *)

let decode (s : string) : t = of_json (Json.parse s)

(* ── message codec ── *)
let%test "Message round-trips a sub-tagged added" =
  match decode (encode (Added { collection = "c"; id = "1"; fields = [ ("n", Bson.int 1) ]; sub = Some "s1" })) with
  | Added a ->
      a.collection = "c" && a.id = "1" && a.sub = Some "s1"
      && (match List.assoc_opt "n" a.fields with Some (Bson.Int 1) -> true | _ -> false)
  | _ -> false

let%test "Message round-trips connect / method / result" =
  let rt m = decode (encode m) in
  (match rt (Connect { session = None; version = "1"; support = [ "1" ] }) with
   | Connect c -> c.version = "1" && c.support = [ "1" ]
   | _ -> false)
  && (match rt (Method { method_ = "m"; params = [ Bson.int 2 ]; id = "i"; random_seed = None }) with
      | Method m -> m.method_ = "m" && m.id = "i"
      | _ -> false)
  && (match rt (Result { id = "i"; error = None; result = Some (Bson.int 5) }) with
      | Result r -> r.id = "i" && r.result = Some (Bson.Int 5)
      | _ -> false)

let%test "Message coerces a numeric error code to a string" =
  match decode {|{"msg":"nosub","id":"x","error":{"error":404,"reason":"nope"}}|} with
  | Nosub { error = Some e; _ } -> e.code = "404"
  | _ -> false

(* ── interop: REAL DDP frames captured off a live Meteor 3.x server (raw /websocket) must decode
   losslessly — the proof the wire stays Meteor-compatible (V1 drop-in), pinning the quirks (numeric
   error codes, nested number/array fields). Ported from the reference repo so fennec's own CI guards
   it. ── *)
let%test "interop: real Meteor connected frame" =
  decode {|{"msg":"connected","session":"bxdCChEZxQFERBpRk"}|}
  = Connected { session = "bxdCChEZxQFERBpRk" }

let%test "interop: real Meteor ready frame" =
  decode {|{"msg":"ready","subs":["auto"]}|} = Ready { subs = [ "auto" ] }

let%test "interop: real Meteor added (simple fields) — untagged, sub=None" =
  decode
    {|{"msg":"added","collection":"meteor_autoupdate_clientVersions","id":"version","fields":{"version":"outdated"}}|}
  = Added
      { collection = "meteor_autoupdate_clientVersions"; id = "version";
        fields = [ ("version", Bson.String "outdated") ]; sub = None }

let%test "interop: real Meteor added with nested number + empty array fields" =
  match
    decode
      {|{"msg":"added","collection":"meteor_autoupdate_clientVersions","id":"web.browser","fields":{"version":"2a7399e79b7bf06e401b39cd9a52242e2d264dd7","versionHmr":1780169750,"assets":[]}}|}
  with
  | Added { id = "web.browser"; fields; _ } ->
      List.assoc_opt "version" fields = Some (Bson.String "2a7399e79b7bf06e401b39cd9a52242e2d264dd7")
      && List.assoc_opt "versionHmr" fields = Some (Bson.Int 1780169750)
      && List.assoc_opt "assets" fields = Some (Bson.Array [])
  | _ -> false

let%test "interop: real Meteor nosub with NUMERIC error code (404 coerced to string)" =
  match
    decode
      {|{"msg":"nosub","id":"bad","error":{"isClientSafe":true,"error":404,"reason":"Subscription '__no_such_pub__' not found","message":"Subscription '__no_such_pub__' not found [404]","errorType":"Meteor.Error"}}|}
  with
  | Nosub { id = "bad"; error = Some e } ->
      e.code = "404"
      && e.reason = Some "Subscription '__no_such_pub__' not found"
      && e.error_type = "Meteor.Error"
  | _ -> false

let%test "wire: Sub round-trips the have payload; absent stays None" =
  (match decode (encode (Sub { id = "s"; name = "n"; params = []; have = Some [ ("c", [ ("1", "abc") ]) ] })) with
   | Sub { have = Some [ ("c", [ ("1", "abc") ]) ]; _ } -> true
   | _ -> false)
  && (match decode {|{"msg":"sub","id":"s","name":"n","params":[]}|} with
      | Sub { have = None; _ } -> true
      | _ -> false)
