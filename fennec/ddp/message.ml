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
  | Some (Json.Number f) ->
      if Float.is_integer f then string_of_int (int_of_float f) else string_of_float f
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
