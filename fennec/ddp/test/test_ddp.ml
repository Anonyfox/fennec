(* DDP layer tests: the EJSON wire codec (round-trips + marker escaping), the message codec
   (round-trips + the numeric-error-code coercion that real Meteor needs), the server session state
   machine (connect/ping/sub→ready/method→result/unsub, all sub-tagged), and SockJS framing. *)

open Fennec_ddp
module B = Bson

(* ── EJSON codec ── *)
let%test "EJSON round-trips a mixed document" =
  let d =
    B.doc
      [ ("n", B.int 1); ("s", B.str "x"); ("when", B.Date 1000L);
        ("id", B.Object_id (String.make 24 'a')); ("xs", B.array [ B.int 1; B.bool true ]) ]
  in
  B.equal (Ejson.decode (Ejson.encode d)) d
let%test "EJSON escapes a marker-shaped document and round-trips it" =
  let d = B.doc [ ("$date", B.int 5) ] in
  B.equal (Ejson.decode (Ejson.encode d)) d
let%test "EJSON preserves Int64 type and magnitude beyond 2^53" =
  (* 2^53 + 1 is not representable as an IEEE-754 double — the old bare-Number encoding lost it *)
  let big = 9_007_199_254_740_993L in
  let d = B.doc [ ("small", B.Int64 7L); ("big", B.Int64 big) ] in
  match Ejson.decode (Ejson.encode d) with
  | B.Document [ ("small", B.Int64 7L); ("big", B.Int64 b) ] -> Int64.equal b big
  | _ -> false

let%test "EJSON keeps a whole number that is larger than 32 bits, which test_in_a_browser asks of JavaScript" =
  let text = {|[3000000000,-3000000000,2147483647,-2147483648,1700000000123,{"$type":"Timestamp","$value":[4294967295,1]}]|} in
  Ejson.encode (Ejson.decode text) = text

(* ── straight into the text ── *)

let any_value =
  let open Hunt_prop.Gen in
  let name = oneof [ oneof_list [ "$date"; "$type"; "$value"; "$binary"; "$escape"; "$oid"; ""; "a"; "ü" ]; string_size (int_bound 5) ] in
  let number = oneof [ float; map (fun n -> float_of_int n /. 100.) int; oneof_list [ nan; infinity; 0.1; 1e15; 1e300; -0. ] ] in
  let whole = oneof [ int; int_range (-1000) 1000; oneof_list [ min_int; max_int; 0 ] ] in
  let plain =
    oneof
      [
        oneof_list B.[ Null; Bool true; Bool false; Min_key; Max_key; Object_id "65f0c0ffee65f0c0ffee65f0"; Decimal128 "12.90"; Int64 9_007_199_254_740_993L ];
        map (fun n -> B.Int n) whole; map (fun f -> B.Float f) number; map (fun s -> B.String s) (string_size (int_bound 12));
        map (fun n -> B.Date (Int64.of_int n)) whole; map (fun s -> B.Symbol s) (string_size (int_bound 3));
      ]
  in
  let fields value = list_size (int_bound 4) (pair name value) in
  sized (fix (fun any size ->
      if size = 0 then plain
      else
        let part = any (size / 4) in
        oneof [ plain; map B.array (list_size (int_bound 4) part); map B.doc (fields part); map (fun scope -> B.Code_with_scope ("f()", scope)) (fields part) ]))

let%prop "what is written straight is what its value of JSON would be" =
  Hunt_prop.forall ~print:(fun v -> Json.to_string (Ejson.of_bson v)) any_value (fun v ->
      let same m = Message.encode m = Json.to_string (Message.to_json m) in
      Ejson.encode v = Json.to_string (Ejson.of_bson v)
      && same (Message.Added { collection = "c"; id = "1"; fields = [ ("$date", v) ]; sub = Some "s" })
      && same (Message.Changed { collection = "c"; id = "1"; fields = [ ("a", v); ("b", v); ("$c", v) ]; cleared = [ "d" ]; sub = None })
      && same (Message.Method { method_ = "m"; params = [ v; v ]; id = "1"; random_seed = Some v })
      && same (Message.Result { id = "1"; error = None; result = Some v }))

let%prop "a number has as many digits as it needs, and comes back as it was" =
  Hunt_prop.forall ~print:string_of_float Hunt_prop.Gen.(oneof [ float; map (fun n -> float_of_int n /. 100.) (int_bound 10_000_000) ]) (fun f ->
      match Json.parse (Json.to_string (Json.Number f)) with Json.Number back -> back = f | _ -> not (Float.is_finite f))

let%test "a price is written as a price" = Ejson.encode (B.array [ B.float 0.1; B.float 12.99; B.float 48.137154; B.float (1. /. 3.) ]) = "[0.1,12.99,48.137154,0.3333333333333333]"

(* A browser hangs up on a frame that is no UTF-8, and asks again: one such text in a collection would shut out whoever subscribes. *)
let%test "what goes out is UTF-8: U+FFFD stands for bytes that are no letter" =
  let written s = Json.to_string (Json.String s) in
  written "Gr\xc3\xbc\xc3\x9fe, \"\xf0\x9f\xa6\x8a\"\n" = "\"Grüße, \\\"🦊\\\"\\n\""
  && written "a\xffb" = "\"a\u{FFFD}b\""
  && written (String.sub "Grü" 0 3) = "\"Gr\u{FFFD}\""
  && written "\xff\001" = "\"\u{FFFD}\\u0001\"" && written "" = "\"\""

let%test "what comes in is UTF-8, or no message" =
  Json.parse_opt "\"Gr\xc3\xbc\xc3\x9fe\"" = Some (Json.String "Grüße")
  && Json.parse_opt "\"a\xffb\"" = None && Json.parse_opt "\"a\xc3" = None && Json.parse_opt "\"a\xc3\"" = None

(* ── message codec ── *)
let%test "Message round-trips a sub-tagged added" =
  match Message.decode (Message.encode (Message.Added { collection = "c"; id = "1"; fields = [ ("n", B.int 1) ]; sub = Some "s1" })) with
  | Message.Added a ->
      a.collection = "c" && a.id = "1" && a.sub = Some "s1"
      && (match List.assoc_opt "n" a.fields with Some (B.Int 1) -> true | _ -> false)
  | _ -> false
let%test "Message round-trips connect / method / result" =
  let rt m = Message.decode (Message.encode m) in
  (match rt (Message.Connect { session = None; version = "1"; support = [ "1" ] }) with
   | Message.Connect c -> c.version = "1" && c.support = [ "1" ]
   | _ -> false)
  && (match rt (Message.Method { method_ = "m"; params = [ B.int 2 ]; id = "i"; random_seed = None }) with
      | Message.Method m -> m.method_ = "m" && m.id = "i"
      | _ -> false)
  && (match rt (Message.Result { id = "i"; error = None; result = Some (B.int 5) }) with
      | Message.Result r -> r.id = "i" && r.result = Some (B.Int 5)
      | _ -> false)
let%test "Message coerces a numeric error code to a string" =
  match Message.decode {|{"msg":"nosub","id":"x","error":{"error":404,"reason":"nope"}}|} with
  | Message.Nosub { error = Some e; _ } -> e.Message.code = "404"
  | _ -> false

(* ── session state machine ── *)
let%test "session: connect emits connected; ping emits pong" =
  let out = ref [] in
  let s = Session.create ~session_id:"S" ~emit:(fun m -> out := m :: !out) ~pubs:(Hashtbl.create 1) ~methods:(Hashtbl.create 1) () in
  Session.dispatch s (Message.Connect { session = None; version = "1"; support = [] });
  Session.dispatch s (Message.Ping { id = Some "p" });
  (* connect now also pushes the connection identity (v2 fennecUser) — anonymous here *)
  match !out with
  | [ Message.Pong { id = Some "p" }; Message.User { id = None }; Message.Connected { session = "S" } ] -> true
  | _ -> false
let%test "session: sub runs the publication sub-tagged and emits ready" =
  let out = ref [] in
  let pubs = Hashtbl.create 1 in
  Hashtbl.replace pubs "feed" (fun _ctx (sink : Session.sink) ->
      sink.added ~collection:"items" ~id:"1" ~fields:[ ("n", B.int 1) ];
      sink.ready ();
      { Session.stop = (fun () -> ()) });
  let s = Session.create ~session_id:"S" ~emit:(fun m -> out := m :: !out) ~pubs ~methods:(Hashtbl.create 1) () in
  Session.dispatch s (Message.Sub { id = "sub1"; name = "feed"; params = []; have = None });
  List.exists (function Message.Added a -> a.sub = Some "sub1" && a.collection = "items" | _ -> false) !out
  && List.exists (function Message.Ready { subs = [ "sub1" ] } -> true | _ -> false) !out
let%test "session: method emits result + updated; unknown pub emits nosub" =
  let out = ref [] in
  let methods = Hashtbl.create 1 in
  Hashtbl.replace methods "sum" (fun _ctx args -> match args with [ B.Int a; B.Int b ] -> B.Int (a + b) | _ -> B.Null);
  let s = Session.create ~session_id:"S" ~emit:(fun m -> out := m :: !out) ~pubs:(Hashtbl.create 1) ~methods () in
  Session.dispatch s (Message.Method { method_ = "sum"; params = [ B.int 2; B.int 3 ]; id = "m1"; random_seed = None });
  Session.dispatch s (Message.Sub { id = "s2"; name = "nope"; params = []; have = None });
  List.exists (function Message.Result { id = "m1"; result = Some (B.Int 5); _ } -> true | _ -> false) !out
  && List.exists (function Message.Updated { methods = [ "m1" ] } -> true | _ -> false) !out
  && List.exists (function Message.Nosub { id = "s2"; error = Some _ } -> true | _ -> false) !out

(* ── sockjs framing ── *)
let%test "sockjs wrap/unwrap round-trip; path detection" =
  let msgs = [ {|{"msg":"ping"}|}; {|{"msg":"pong"}|} ] in
  Sockjs.unwrap (Sockjs.wrap msgs) = msgs
  && Sockjs.is_sockjs_path "/sockjs/abc/def/websocket"
  && not (Sockjs.is_sockjs_path "/websocket")

(* ── audit regressions ── *)
let%test "EJSON escapes a $value-first marker-shaped document (no silent type corruption)" =
  let d = B.doc [ ("$value", B.str "x"); ("$type", B.str "oid") ] in
  B.equal (Ejson.decode (Ejson.encode d)) d
let%test "JSON serializes non-finite numbers as null (valid wire bytes)" =
  Json.to_string (Json.Number (1.0 /. 0.0)) = "null" && Json.to_string (Json.Number nan) = "null"
let%test "JSON rejects trailing garbage and a lone minus" =
  (match Json.parse_opt "1 xyz" with None -> true | Some _ -> false)
  && (match Json.parse_opt "-" with None -> true | Some _ -> false)
  && (match Json.parse_opt "[1,2]" with Some (Json.List _) -> true | _ -> false)
let%test "session: a method's Method_error is reported, not collapsed to 500" =
  let out = ref [] in
  let methods = Hashtbl.create 1 in
  Hashtbl.replace methods "boom" (fun _ctx _ -> raise (Session.Method_error { code = "403"; reason = "Not authorized" }));
  let s = Session.create ~session_id:"S" ~emit:(fun m -> out := m :: !out) ~pubs:(Hashtbl.create 1) ~methods () in
  Session.dispatch s (Message.Method { method_ = "boom"; params = []; id = "m"; random_seed = None });
  List.exists
    (function
      | Message.Result { error = Some e; _ } -> e.Message.code = "403" && e.Message.reason = Some "Not authorized"
      | _ -> false)
    !out

let%test "session: publication receives the current user_id, including anonymous" =
  let out = ref [] in
  let pubs = Hashtbl.create 1 in
  Hashtbl.replace pubs "who" (fun (ctx : Session.publication_ctx) (sink : Session.sink) ->
      sink.added ~collection:"sessions" ~id:"1"
        ~fields:[ ("userId", (match ctx.Session.user_id with Some uid -> B.str uid | None -> B.Null)) ];
      sink.ready ();
      { Session.stop = (fun () -> ()) });
  let s =
    Session.create ~user_id:"cookie-user" ~session_id:"S" ~emit:(fun m -> out := m :: !out) ~pubs
      ~methods:(Hashtbl.create 1) ()
  in
  Session.dispatch s (Message.Sub { id = "sub1"; name = "who"; params = []; have = None });
  List.exists
    (function
      | Message.Added { fields; _ } -> List.assoc_opt "userId" fields = Some (B.String "cookie-user")
      | _ -> false)
    !out
  &&
  let out = ref [] in
  let s = Session.create ~session_id:"S2" ~emit:(fun m -> out := m :: !out) ~pubs ~methods:(Hashtbl.create 1) () in
  Session.dispatch s (Message.Sub { id = "sub2"; name = "who"; params = []; have = None });
  List.exists
    (function
      | Message.Added { fields; _ } -> List.assoc_opt "userId" fields = Some B.Null
      | _ -> false)
    !out

let%test "session: a throwing publication emits Nosub, not a hang" =
  let out = ref [] in
  let pubs = Hashtbl.create 1 in
  Hashtbl.replace pubs "boom" (fun _ctx (_ : Session.sink) -> failwith "publication boom");
  let s = Session.create ~session_id:"S" ~emit:(fun m -> out := m :: !out) ~pubs ~methods:(Hashtbl.create 1) () in
  Session.dispatch s (Message.Sub { id = "sub1"; name = "boom"; params = []; have = None });
  List.exists (function Message.Nosub { id = "sub1"; error = Some _ } -> true | _ -> false) !out

let%test "session: set_user_id rebinds the connection's user for subsequent methods" =
  let out = ref [] in
  let methods = Hashtbl.create 2 in
  Hashtbl.replace methods "login" (fun ctx _ -> ctx.Session.set_user_id (Some "alice"); B.Bool true);
  Hashtbl.replace methods "whoami" (fun ctx _ ->
      match ctx.Session.user_id with Some u -> B.str u | None -> B.Null);
  let s = Session.create ~session_id:"S" ~emit:(fun m -> out := m :: !out) ~pubs:(Hashtbl.create 1) ~methods () in
  Session.dispatch s (Message.Method { method_ = "whoami"; params = []; id = "m1"; random_seed = None });
  Session.dispatch s (Message.Method { method_ = "login"; params = []; id = "m2"; random_seed = None });
  Session.dispatch s (Message.Method { method_ = "whoami"; params = []; id = "m3"; random_seed = None });
  List.exists (function Message.Result { id = "m1"; result = Some B.Null; _ } -> true | _ -> false) !out
  && List.exists (function Message.Result { id = "m3"; result = Some (B.String "alice"); _ } -> true | _ -> false) !out
  && Session.user_id s = Some "alice"

let%test "session: initial user_id is visible to the first method" =
  let out = ref [] in
  let methods = Hashtbl.create 1 in
  Hashtbl.replace methods "whoami" (fun ctx _ ->
      match ctx.Session.user_id with Some u -> B.str u | None -> B.Null);
  let s =
    Session.create ~user_id:"cookie-user" ~session_id:"S" ~emit:(fun m -> out := m :: !out)
      ~pubs:(Hashtbl.create 1) ~methods ()
  in
  Session.dispatch s (Message.Method { method_ = "whoami"; params = []; id = "m1"; random_seed = None });
  Session.user_id s = Some "cookie-user"
  && List.exists (function Message.Result { id = "m1"; result = Some (B.String "cookie-user"); _ } -> true | _ -> false) !out

(* ── interop: REAL DDP frames captured off a live Meteor 3.x server (raw /websocket) must decode
   losslessly — the proof the wire stays Meteor-compatible (V1 drop-in), pinning the quirks (numeric
   error codes, nested number/array fields). Ported from the reference repo so fennec's own CI guards
   it. ── *)
let%test "interop: real Meteor connected frame" =
  Message.decode {|{"msg":"connected","session":"bxdCChEZxQFERBpRk"}|}
  = Message.Connected { session = "bxdCChEZxQFERBpRk" }
let%test "interop: real Meteor ready frame" =
  Message.decode {|{"msg":"ready","subs":["auto"]}|} = Message.Ready { subs = [ "auto" ] }
let%test "interop: real Meteor added (simple fields) — untagged, sub=None" =
  Message.decode
    {|{"msg":"added","collection":"meteor_autoupdate_clientVersions","id":"version","fields":{"version":"outdated"}}|}
  = Message.Added
      { collection = "meteor_autoupdate_clientVersions"; id = "version";
        fields = [ ("version", B.String "outdated") ]; sub = None }
let%test "interop: real Meteor added with nested number + empty array fields" =
  match
    Message.decode
      {|{"msg":"added","collection":"meteor_autoupdate_clientVersions","id":"web.browser","fields":{"version":"2a7399e79b7bf06e401b39cd9a52242e2d264dd7","versionHmr":1780169750118,"assets":[]}}|}
  with
  | Message.Added { id = "web.browser"; fields; _ } ->
      List.assoc_opt "version" fields = Some (B.String "2a7399e79b7bf06e401b39cd9a52242e2d264dd7")
      && List.assoc_opt "versionHmr" fields = Some (B.Int 1780169750118)
      && List.assoc_opt "assets" fields = Some (B.Array [])
  | _ -> false
let%test "interop: real Meteor nosub with NUMERIC error code (404 coerced to string)" =
  match
    Message.decode
      {|{"msg":"nosub","id":"bad","error":{"isClientSafe":true,"error":404,"reason":"Subscription '__no_such_pub__' not found","message":"Subscription '__no_such_pub__' not found [404]","errorType":"Meteor.Error"}}|}
  with
  | Message.Nosub { id = "bad"; error = Some e } ->
      e.Message.code = "404"
      && e.Message.reason = Some "Subscription '__no_such_pub__' not found"
      && e.Message.error_type = "Meteor.Error"
  | _ -> false
let%test "interop: encode produces exact Meteor wire bytes (V1 byte-identity, sub omitted when None)" =
  Message.encode (Message.Connect { session = None; version = "1"; support = [ "1" ] })
  = {|{"msg":"connect","version":"1","support":["1"]}|}
  && Message.encode
       (Message.Added { collection = "tasks"; id = "1"; fields = [ ("title", B.str "hi") ]; sub = None })
     = {|{"msg":"added","collection":"tasks","id":"1","fields":{"title":"hi"}}|}

(* ── delta resync (v2): the sink wrapper turns a full replay into a difference ── *)
let%test "resync_wrap: skips matching docs, passes changed/new ones, removes the dead at ready" =
  let out = ref [] in
  let sink =
    { Session.added = (fun ~collection ~id ~fields:_ -> out := ("added", collection, id) :: !out);
      changed = (fun ~collection ~id ~fields:_ ~cleared:_ -> out := ("changed", collection, id) :: !out);
      removed = (fun ~collection ~id -> out := ("removed", collection, id) :: !out);
      ready = (fun () -> out := ("ready", "", "") :: !out) }
  in
  let f_same = [ ("n", B.int 1) ] and f_diff = [ ("n", B.int 2) ] in
  let have = [ ("c", [ ("same", Doc_hash.fields f_same); ("stale", Doc_hash.fields f_same); ("dead", "x") ]) ] in
  let w = Session.resync_wrap ~have sink in
  w.Session.added ~collection:"c" ~id:"same" ~fields:f_same; (* matching → skipped *)
  w.Session.added ~collection:"c" ~id:"stale" ~fields:f_diff; (* held but different → passes *)
  w.Session.added ~collection:"c" ~id:"new" ~fields:f_same; (* not held → passes *)
  w.Session.ready ();
  w.Session.added ~collection:"c" ~id:"live" ~fields:f_same; (* post-ready → inert passthrough *)
  let ms = List.rev !out in
  ms = [ ("added", "c", "stale"); ("added", "c", "new"); ("removed", "c", "dead"); ("ready", "", "");
         ("added", "c", "live") ]

let%test "doc hash: field order does not matter; values do" =
  Doc_hash.fields [ ("a", B.int 1); ("b", B.str "x") ] = Doc_hash.fields [ ("b", B.str "x"); ("a", B.int 1) ]
  && Doc_hash.fields [ ("a", B.int 1) ] <> Doc_hash.fields [ ("a", B.int 2) ]
  && Doc_hash.fields [ ("seen", B.float 1766563300.) ] <> Doc_hash.fields [ ("seen", B.float 1766563900.5) ]
  && Doc_hash.fields [ ("a", B.str {|x",b:"y|}) ] <> Doc_hash.fields [ ("a", B.str "x"); ("b", B.str "y") ]

let%test "doc hash: a document has the same one before and after the wire" =
  let fields =
    [ ("whole", B.float 1e6); ("part", B.float 0.1); ("large", B.Int64 9_007_199_254_740_993L); ("at", B.Date 1766563300123L);
      ("in", B.doc [ ("name", B.Symbol "s"); ("none", B.Null) ]) ]
  in
  match Message.decode (Message.encode (Added { collection = "c"; id = "1"; fields; sub = None })) with
  | Added { fields = arrived; _ } -> Doc_hash.fields arrived = Doc_hash.fields fields
  | _ -> false

(* An open page has its own copy of this code, which can be older than the server's. *)
let%test "doc hash: fingerprint value is stable (wire contract)" =
  Doc_hash.fields [ ("name", B.str "Ada"); ("age", B.int 36) ] = "54818a7623c9"

let%test "wire: Sub round-trips the have payload; absent stays None" =
  (match Message.decode (Message.encode (Message.Sub { id = "s"; name = "n"; params = []; have = Some [ ("c", [ ("1", "abc") ]) ] })) with
   | Message.Sub { have = Some [ ("c", [ ("1", "abc") ]) ]; _ } -> true
   | _ -> false)
  && (match Message.decode {|{"msg":"sub","id":"s","name":"n","params":[]}|} with
      | Message.Sub { have = None; _ } -> true
      | _ -> false)

let () = exit (Hunt_unit.run ())
