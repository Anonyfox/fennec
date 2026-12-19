(* The dev mailbox — every mail the app delivers in development, readable at /_fennec/mailbox on every
   endpoint. Zero app code: {!Fennec.serve} installs it in dev only (production never captures, stores
   or mounts anything). The Rails letter_opener_web / Phoenix Swoosh-preview idea, without the wiring.

   Capture rides [Mail.set_dev_capture], which fires at DELIVERY (an inline send, or the outbox worker
   for a workflow's mail), so the box shows exactly what went out — a mail whose transaction rolled back
   never appears. Messages are kept IN THE APP'S DATABASE (the "_fennec_mailbox" collection), so the box
   follows the database's lifecycle for free: it survives `fennec dev`'s restart-on-edit on the durable
   dev DB, and every isolated test instance starts with an empty one of its own — which makes it a test
   oracle too: GET /_fennec/mailbox/messages.json lists what an http suite's actions sent. With no
   database configured it falls back to an in-process list.

   Routes (all under /_fennec/mailbox, answered before the app's own pipeline):
     GET   /_fennec/mailbox                 the inbox: the list + the selected message (?id=…, else newest)
     GET   /_fennec/mailbox/messages.json   every message, newest first (headers, text, html, attachments)
     GET   /_fennec/mailbox/head.json       {"count","latest"} — what the open page polls to refresh itself
     GET   /_fennec/mailbox/<id>/html       the HTML body alone, sandboxed (the page frames it)
     GET   /_fennec/mailbox/<id>.eml        the raw RFC-5322 message, to open in a real mail client
     POST  /_fennec/mailbox/clear           empty the box (needs the X-Fennec-Mailbox header: a cross-site
                                            form can't send one, so no CSRF token is needed) *)

open Paw
module Mail = Fennec_mail
module B = Bson
module Dyn = Fennec_mongo_dynamic.Dynamic
module Json = Fennec_mongo_bson_json.Bson_json

let prefix = "/_fennec/mailbox"
let keep = 200 (* the newest [keep] messages are retained; older ones are pruned on capture *)

(* ──── the store ──── *)

type stored = {
  id : string;
  at : float;
  from : string;
  to_ : string;
  cc : string;
  bcc : string;
  reply_to : string;
  subject : string;
  text : string;
  html : string;
  eml : string;
  attachments : (string * string * int) list; (* filename, content type, bytes *)
}

let to_doc (m : stored) =
  B.doc
    [ ("at", B.float m.at); ("from", B.str m.from); ("to", B.str m.to_); ("cc", B.str m.cc); ("bcc", B.str m.bcc);
      ("reply_to", B.str m.reply_to); ("subject", B.str m.subject); ("text", B.str m.text); ("html", B.str m.html);
      ("eml", B.str m.eml);
      ( "attachments",
        B.Array
          (List.map
             (fun (f, ct, n) -> B.doc [ ("filename", B.str f); ("content_type", B.str ct); ("size", B.int n) ])
             m.attachments) ) ]

let of_doc (d : B.t) =
  let s k = Option.value ~default:"" (B.get_string d k) in
  let id = match B.get d "_id" with Some (B.String s) | Some (B.Object_id s) -> s | _ -> "" in
  let attachments =
    match B.get d "attachments" with
    | Some (B.Array l) ->
      List.map
        (fun a ->
          ( Option.value ~default:"" (B.get_string a "filename"),
            Option.value ~default:"" (B.get_string a "content_type"),
            match B.get a "size" with Some (B.Int n) -> n | Some (B.Int64 n) -> Int64.to_int n | _ -> 0 ))
        l
    | _ -> []
  in
  { id; at = Option.value ~default:0. (B.get_float d "at"); from = s "from"; to_ = s "to"; cc = s "cc"; bcc = s "bcc";
    reply_to = s "reply_to"; subject = s "subject"; text = s "text"; html = s "html"; eml = s "eml"; attachments }

(* Two backings behind one tiny interface: the app's database (the normal case) or, when none is
   configured, an in-process list. Chosen once at {!install}. *)
type store = {
  add : stored -> string; (* returns the id *)
  all : unit -> stored list; (* newest first *)
  clear : unit -> unit;
}

let db_store coll =
  let all () =
    Dyn.find coll (Fennec_mongo_backend.query ~sort:(B.doc [ ("at", B.int (-1)) ]) ()) |> List.map of_doc
  in
  { add =
      (fun m ->
        let id = Dyn.insert coll (to_doc m) in
        (* prune past [keep]: everything older than the [keep]-th newest *)
        (match
           Dyn.find coll (Fennec_mongo_backend.query ~sort:(B.doc [ ("at", B.int (-1)) ]) ~skip:(keep - 1) ~limit:1 ())
         with
        | [ oldest_kept ] -> (
          match B.get_float oldest_kept "at" with
          | Some t -> ignore (Dyn.remove coll (B.doc [ ("at", B.doc [ ("$lt", B.float t) ]) ]))
          | None -> ())
        | _ -> ());
        id);
    all;
    clear = (fun () -> ignore (Dyn.remove coll (B.doc []))) }

let memory_store () =
  let box = Atomic.make [] and next = Atomic.make 0 in
  let rec add m =
    let id = string_of_int (Atomic.fetch_and_add next 1 + 1) in
    let cur = Atomic.get box in
    let nxt = List.filteri (fun i _ -> i < keep) ({ m with id } :: cur) in
    if Atomic.compare_and_set box cur nxt then id else add m
  in
  { add; all = (fun () -> Atomic.get box); clear = (fun () -> Atomic.set box []) }

let store : store option Atomic.t = Atomic.make None

(* ──── capture ──── *)

let addrs l = String.concat ", " (List.map Mail.Address.to_header l)

let of_mail (m : Mail.t) =
  { id = ""; at = Unix.gettimeofday (); from = Mail.Address.to_header m.Mail.from; to_ = addrs m.Mail.to_;
    cc = addrs m.Mail.cc; bcc = addrs m.Mail.bcc;
    reply_to = (match m.Mail.reply_to with Some a -> Mail.Address.to_header a | None -> "");
    subject = m.Mail.subject; text = Option.value ~default:"" m.Mail.text; html = Option.value ~default:"" m.Mail.html;
    eml = (try Mail.to_mime m with _ -> "");
    attachments =
      List.map (fun (a : Mail.attachment) -> (a.Mail.filename, a.Mail.content_type, String.length a.Mail.content)) m.Mail.attachments }

let capture (m : Mail.t) =
  match Atomic.get store with
  | None -> ()
  | Some st ->
    let id = st.add (of_mail m) in
    (* one line in the dev terminal pointing at the rendered message *)
    Printf.eprintf "  ✉ %s → %s\n%!" m.Mail.subject (Paw.Url.absolute (prefix ^ "?id=" ^ Paw.Http.percent_encode id))

(* [install ()] picks the backing (the app's database when one is configured, else in-process) and
   starts capturing. Called by {!Fennec.serve} in dev, after the data layer boots. *)
let install () =
  let st =
    match Dyn.collection ~name:"_fennec_mailbox" () with
    | coll -> (
      try
        ignore (Dyn.count coll (B.doc []));
        (try Dyn.ensure_index coll ~name:"at" ~keys:(B.doc [ ("at", B.int (-1)) ]) ~unique:false ~sparse:false with _ -> ());
        db_store coll
      with _ -> memory_store ())
    | exception _ -> memory_store ()
  in
  Atomic.set store (Some st);
  Mail.set_dev_capture capture

(* ──── rendering ──── *)

let esc s =
  let b = Buffer.create (String.length s + 16) in
  String.iter
    (function
      | '<' -> Buffer.add_string b "&lt;" | '>' -> Buffer.add_string b "&gt;" | '&' -> Buffer.add_string b "&amp;"
      | '"' -> Buffer.add_string b "&quot;" | '\'' -> Buffer.add_string b "&#39;" | c -> Buffer.add_char b c)
    s;
  Buffer.contents b

(* escape the text body, turning each http(s) URL into a link — a verify/reset link is the usual reason a
   developer opens the box, so it must be one click away *)
let linkify text =
  let n = String.length text and b = Buffer.create (String.length text + 64) in
  let url_char c = not (c = ' ' || c = '\n' || c = '\t' || c = '\r' || c = '<' || c = '>' || c = '"') in
  let rec go i =
    if i >= n then ()
    else
      let at p = i + String.length p <= n && String.sub text i (String.length p) = p in
      if at "http://" || at "https://" then (
        let j = ref i in
        while !j < n && url_char text.[!j] do incr j done;
        (* a sentence's closing punctuation is not part of the URL *)
        while !j > i && (match text.[!j - 1] with '.' | ',' | ';' | ':' | ')' | '!' | '?' -> true | _ -> false) do decr j done;
        let u = esc (String.sub text i (!j - i)) in
        Buffer.add_string b (Printf.sprintf {|<a href="%s" target="_blank" rel="noopener">%s</a>|} u u);
        go !j)
      else (Buffer.add_string b (esc (String.make 1 text.[i])); go (i + 1))
  in
  go 0;
  Buffer.contents b

let when_ t =
  let tm = Unix.localtime t in
  let mon = [| "Jan"; "Feb"; "Mar"; "Apr"; "May"; "Jun"; "Jul"; "Aug"; "Sep"; "Oct"; "Nov"; "Dec" |] in
  Printf.sprintf "%s %d, %02d:%02d:%02d" mon.(tm.Unix.tm_mon) tm.Unix.tm_mday tm.Unix.tm_hour tm.Unix.tm_min tm.Unix.tm_sec

let size n = if n < 1024 then Printf.sprintf "%d B" n else Printf.sprintf "%.1f KB" (float_of_int n /. 1024.)
let link id = prefix ^ "?id=" ^ Paw.Http.percent_encode id
let enc = Paw.Http.percent_encode

let style =
  {|*{box-sizing:border-box}body{margin:0;font:14px/1.45 system-ui,-apple-system,"Segoe UI",sans-serif;color:#1d1f1b;background:#f4f2ec;height:100vh;display:flex;flex-direction:column}
header{display:flex;align-items:center;gap:1rem;padding:.7rem 1.1rem;background:#1d1f1b;color:#f4f2ec}
header h1{font-size:1rem;margin:0;font-weight:650;letter-spacing:.02em}header .n{opacity:.6}
header button{margin-left:auto;font:inherit;background:transparent;color:#f4f2ec;border:1px solid #5b5e55;border-radius:6px;padding:.25rem .7rem;cursor:pointer}
header button:hover{border-color:#f4f2ec}
main{flex:1;display:grid;grid-template-columns:minmax(16rem,22rem) 1fr;min-height:0}
nav{overflow:auto;border-right:1px solid #ddd8cb;background:#fbfaf6}
nav a{display:block;padding:.65rem 1rem;border-bottom:1px solid #ebe7dc;color:inherit;text-decoration:none}
nav a:hover{background:#f1eee5}nav a.on{background:#e6e1d3}
nav .s{font-weight:600;white-space:nowrap;overflow:hidden;text-overflow:ellipsis}
nav .m{font-size:12px;color:#6c6f66;display:flex;justify-content:space-between;gap:.5rem}
nav .m span:first-child{white-space:nowrap;overflow:hidden;text-overflow:ellipsis}
section{overflow:auto;padding:1.2rem 1.6rem;display:flex;flex-direction:column;gap:1rem}
h2{margin:0;font-size:1.25rem}
dl{display:grid;grid-template-columns:max-content 1fr;gap:.2rem 1rem;margin:0;font-size:13px}dt{color:#6c6f66}dd{margin:0}
.tools{display:flex;gap:.8rem;font-size:13px}.tools a{color:#7a4a1e}
iframe{width:100%;min-height:28rem;flex:1;border:1px solid #ddd8cb;border-radius:8px;background:#fff}
pre a{color:#7a4a1e}pre{margin:0;padding:1rem;background:#fff;border:1px solid #ddd8cb;border-radius:8px;white-space:pre-wrap;font:13px/1.5 ui-monospace,Menlo,monospace}
h3{margin:.2rem 0 -.4rem;font-size:12px;text-transform:uppercase;letter-spacing:.08em;color:#6c6f66}
.empty{margin:auto;text-align:center;color:#6c6f66}.empty b{display:block;font-size:1.1rem;color:#1d1f1b;margin-bottom:.3rem}
ul.att{margin:0;padding-left:1.1rem;font-size:13px}|}

(* refresh when a new message lands (or the box is cleared elsewhere); clear posts with the guard header *)
let script latest =
  Printf.sprintf
    {|<script>(function(){var seen=%S;setInterval(function(){fetch(%S,{cache:"no-store"}).then(function(r){return r.json()}).then(function(h){if((h.latest||"")!==seen)location.href=%S}).catch(function(){})},1500);var b=document.getElementById("clear");if(b)b.onclick=function(){fetch(%S,{method:"POST",headers:{"X-Fennec-Mailbox":"clear"}}).then(function(){location.href=%S})}})()</script>|}
    latest (prefix ^ "/head.json") prefix (prefix ^ "/clear") prefix

let page ~(selected : string option) (msgs : stored list) =
  let current =
    match selected with
    | Some id -> List.find_opt (fun m -> m.id = id) msgs
    | None -> (match msgs with m :: _ -> Some m | [] -> None)
  in
  let item m =
    Printf.sprintf {|<a href="%s"%s data-mail="%s"><div class="s">%s</div><div class="m"><span>%s</span><span>%s</span></div></a>|}
      (esc (link m.id))
      (if Some m.id = Option.map (fun c -> c.id) current then {| class="on"|} else "")
      (esc m.id) (esc (if m.subject = "" then "(no subject)" else m.subject)) (esc m.to_) (esc (when_ m.at))
  in
  let row k v = if v = "" then "" else Printf.sprintf "<dt>%s</dt><dd>%s</dd>" k (esc v) in
  let detail =
    match current with
    | None ->
      {|<div class="empty"><b>No mail yet</b>Anything the app sends in development lands here.</div>|}
    | Some m ->
      String.concat ""
        [ Printf.sprintf "<h2>%s</h2>" (esc (if m.subject = "" then "(no subject)" else m.subject));
          "<dl>"; row "From" m.from; row "To" m.to_; row "Cc" m.cc; row "Bcc" m.bcc; row "Reply-To" m.reply_to;
          row "Sent" (when_ m.at); "</dl>";
          Printf.sprintf {|<div class="tools"><a href="%s/%s.eml" download>Download .eml</a>%s</div>|} prefix (enc m.id)
            (if m.html <> "" then Printf.sprintf {|<a href="%s/%s/html" target="_blank">Open HTML in a tab</a>|} prefix (enc m.id) else "");
          (if m.html <> "" then
             Printf.sprintf {|<h3>HTML</h3><iframe sandbox src="%s/%s/html" title="HTML body"></iframe>|} prefix (enc m.id)
           else "");
          (if m.text <> "" then Printf.sprintf "<h3>Text</h3><pre>%s</pre>" (linkify m.text) else "");
          (match m.attachments with
           | [] -> ""
           | l ->
             "<h3>Attachments</h3><ul class=\"att\">"
             ^ String.concat "" (List.map (fun (f, ct, n) -> Printf.sprintf "<li>%s — %s, %s</li>" (esc f) (esc ct) (size n)) l)
             ^ "</ul>") ]
  in
  let n = List.length msgs in
  Printf.sprintf
    {|<!doctype html><html lang="en"><head><meta charset="utf-8"><meta name="viewport" content="width=device-width,initial-scale=1"><meta name="robots" content="noindex"><title>Dev mailbox (%d)</title><style>%s</style></head><body><header><h1>✉ Dev mailbox</h1><span class="n">%d message%s · development only</span>%s</header><main><nav>%s</nav><section>%s</section></main>%s</body></html>|}
    n style n (if n = 1 then "" else "s")
    (if n > 0 then {|<button id="clear" type="button">Clear</button>|} else "")
    (String.concat "" (List.map item msgs))
    detail
    (script (match msgs with m :: _ -> m.id | [] -> ""))

let messages_json msgs =
  Json.to_relaxed_string
    (B.doc
       [ ( "messages",
           B.Array
             (List.map
                (fun m ->
                  B.doc
                    [ ("id", B.str m.id); ("at", B.float m.at); ("from", B.str m.from); ("to", B.str m.to_);
                      ("cc", B.str m.cc); ("bcc", B.str m.bcc); ("reply_to", B.str m.reply_to); ("subject", B.str m.subject);
                      ("text", B.str m.text); ("html", B.str m.html);
                      ( "attachments",
                        B.Array
                          (List.map
                             (fun (f, ct, n) -> B.doc [ ("filename", B.str f); ("content_type", B.str ct); ("size", B.int n) ])
                             m.attachments) ) ])
                msgs) ) ])

(* ──── the paw ──── *)

let starts_with s p = String.length s >= String.length p && String.sub s 0 (String.length p) = p
let ends_with s p = String.length s >= String.length p && String.sub s (String.length s - String.length p) (String.length p) = p
let no_store = [ ("cache-control", "no-store") ]

let paw : Paw.t =
 fun c ->
  let path = Conn.path c in
  if not (path = prefix || starts_with path (prefix ^ "/")) then c
  else
    match Atomic.get store with
    | None -> c
    | Some st -> (
      let rest = if path = prefix then "" else String.sub path (String.length prefix + 1) (String.length path - String.length prefix - 1) in
      let find id = List.find_opt (fun m -> m.id = id) (st.all ()) in
      let decode = Paw.Http.percent_decode in
      match (Conn.meth c, rest) with
      | Http.GET, "" ->
        let selected = List.assoc_opt "id" (Conn.query_params c) in
        Conn.html ~headers:no_store c (page ~selected (st.all ()))
      | Http.GET, "messages.json" -> Conn.json ~headers:no_store c (messages_json (st.all ()))
      | Http.GET, "head.json" ->
        let all = st.all () in
        Conn.json ~headers:no_store c
          (Json.to_relaxed_string
             (B.doc [ ("count", B.int (List.length all)); ("latest", B.str (match all with m :: _ -> m.id | [] -> "")) ]))
      | Http.POST, "clear" ->
        if Conn.req_header c "x-fennec-mailbox" = Some "clear" then (st.clear (); Conn.text ~status:204 c "")
        else Conn.text ~status:403 c "send the X-Fennec-Mailbox: clear header"
      | Http.GET, r when ends_with r "/html" -> (
        match find (decode (String.sub r 0 (String.length r - 5))) with
        | Some m ->
          (* the mail's own HTML, isolated: no scripts, no same-origin access, just its styles and images *)
          Conn.html
            ~headers:
              (( "content-security-policy",
                 "sandbox; default-src 'none'; img-src * data:; style-src 'unsafe-inline' *; font-src * data:" )
               :: no_store)
            c m.html
        | None -> Conn.text ~status:404 c "no such message")
      | Http.GET, r when ends_with r ".eml" -> (
        match find (decode (String.sub r 0 (String.length r - 4))) with
        | Some m ->
          Conn.respond c
            (Http.respond ~content_type:"message/rfc822"
               ~headers:[ ("content-disposition", Printf.sprintf "attachment; filename=\"mail-%s.eml\"" m.id) ]
               m.eml)
        | None -> Conn.text ~status:404 c "no such message")
      | _ -> Conn.text ~status:404 c "no such mailbox route")

(* ──── tests ──── *)

let _mail ?html ?(subject = "Hello <you>") () =
  Mail.make ~from:(Mail.Address.v ~name:"Shop" "shop@x.test") ~to_:[ Mail.Address.v "a@x.test" ] ~subject ~text:"hi & bye"
    ?html ()

let%test "the page escapes what the mail says and frames HTML in a sandbox" =
  let m = { (of_mail (_mail ~html:"<b>bold</b>" ())) with id = "7" } in
  let html = page ~selected:None [ m ] in
  Fennec_hunt_unit.str_contains html "Hello &lt;you&gt;"
  && Fennec_hunt_unit.str_contains html "hi &amp; bye"
  && Fennec_hunt_unit.str_contains html {|<iframe sandbox src="/_fennec/mailbox/7/html"|}
  && not (Fennec_hunt_unit.str_contains html "<b>bold</b>")

let%test "an empty box says so" = Fennec_hunt_unit.str_contains (page ~selected:None []) "No mail yet"

let%test "the in-process store keeps the newest first and caps at keep" =
  let st = memory_store () in
  for i = 1 to keep + 5 do ignore (st.add { (of_mail (_mail ~subject:(string_of_int i) ())) with id = "" }) done;
  let all = st.all () in
  List.length all = keep && (List.hd all).subject = string_of_int (keep + 5)

let%test "the JSON feed carries what a test asserts on" =
  let m = { (of_mail (_mail ())) with id = "1" } in
  let j = messages_json [ m ] in
  Fennec_hunt_unit.str_contains j {|"subject":"Hello <you>"|} && Fennec_hunt_unit.str_contains j {|"to":"a@x.test"|}

let%test "links in the text body are clickable; trailing punctuation stays text" =
  linkify "Verify: https://x.test/verify?token=a&b=1. Thanks <3"
  = {|Verify: <a href="https://x.test/verify?token=a&amp;b=1" target="_blank" rel="noopener">https://x.test/verify?token=a&amp;b=1</a>. Thanks &lt;3|}
