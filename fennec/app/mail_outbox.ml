(* Bridge Mail through the effects outbox — invisible machinery, installed by {!Fennec.serve}. A
   [Mail.send] made inside a workflow body (a transaction is open) or a reaction ([@after]) is recorded
   in the outbox and delivered durably by the worker, and so is each [Mail.send_later], if the app has a database; a send made anywhere
   else (a request handler) is sent inline, unchanged. This lives in the app layer because it joins Mail (a
   transport) and the workflow outbox (orchestration) — neither depends on the other; the bridge is two
   refs the framework wires at boot, so the layering stays clean. *)

module B = Bson
module Mail = Fennec_mail
module Outbox = Fennec_pulse_workflow.Outbox
module Workflow = Fennec_pulse_workflow.Workflow

(* ---- Mail.t <-> Bson: the durable outbox payload (the worker re-sends from this after a crash) ---- *)

let addr_to_bson (a : Mail.Address.t) =
  B.doc (("email", B.str a.Mail.Address.email) :: (match a.Mail.Address.name with Some n -> [ ("name", B.str n) ] | None -> []))

let addr_of_bson d = Mail.Address.v ?name:(B.get_string d "name") (Option.value ~default:"" (B.get_string d "email"))
let addrs_to_bson l = B.Array (List.map addr_to_bson l)
let addrs_of_bson = function B.Array l -> List.map addr_of_bson l | _ -> []
let opt_str = function Some s -> B.str s | None -> B.Null
let str_opt = function B.String s -> Some s | _ -> None

(* what a file holds is no text: a mongod refuses a string that is not UTF-8 *)
let bytes_to_bson content = B.Binary { subtype = 0; data = content }

let bytes_of_bson = function
  | Some (B.Binary { data; _ }) -> Some data
  | Some (B.String content) -> Some content (* as it was written until December 2026 *)
  | _ -> None

let%test "a mail that an older version has left there is still sent" =
  bytes_of_bson (Some (B.String "\xff\x00")) = Some "\xff\x00"

let mail_to_bson (m : Mail.t) : B.t =
  B.doc
    [ ("from", addr_to_bson m.Mail.from); ("to", addrs_to_bson m.Mail.to_); ("cc", addrs_to_bson m.Mail.cc);
      ("bcc", addrs_to_bson m.Mail.bcc);
      ("reply_to", (match m.Mail.reply_to with Some a -> addr_to_bson a | None -> B.Null));
      ("subject", B.str m.Mail.subject); ("text", opt_str m.Mail.text); ("html", opt_str m.Mail.html);
      ("headers", B.Array (List.map (fun (k, v) -> B.doc [ ("k", B.str k); ("v", B.str v) ]) m.Mail.headers));
      ( "attachments",
        B.Array
          (List.map
             (fun (a : Mail.attachment) ->
               B.doc [ ("filename", B.str a.Mail.filename); ("content_type", B.str a.Mail.content_type); ("content", bytes_to_bson a.Mail.content) ])
             m.Mail.attachments) ) ]

let mail_of_bson (d : B.t) : Mail.t =
  let get k = Option.value ~default:B.Null (B.get d k) in
  let headers =
    match get "headers" with
    | B.Array l -> List.filter_map (fun h -> match (B.get_string h "k", B.get_string h "v") with Some k, Some v -> Some (k, v) | _ -> None) l
    | _ -> []
  in
  let attachments =
    match get "attachments" with
    | B.Array l ->
      List.filter_map
        (fun a ->
          match (B.get_string a "filename", B.get_string a "content_type", bytes_of_bson (B.get a "content")) with
          | Some f, Some ct, Some c -> Some { Mail.filename = f; content_type = ct; content = c }
          | _ -> None)
        l
    | _ -> []
  in
  Mail.make ~from:(addr_of_bson (get "from")) ~to_:(addrs_of_bson (get "to")) ~cc:(addrs_of_bson (get "cc"))
    ~bcc:(addrs_of_bson (get "bcc"))
    ?reply_to:(match get "reply_to" with B.Document _ as a -> Some (addr_of_bson a) | _ -> None)
    ~subject:(Option.value ~default:"" (B.get_string d "subject"))
    ?text:(str_opt (get "text")) ?html:(str_opt (get "html")) ~headers ~attachments ()

let%test_unit "a mail comes out of the outbox as it went in" =
  let one = Mail.Address.v ~name:"Jörg" "joerg@x.com" and other = Mail.Address.v "b@x.com" in
  let content = String.init 256 Char.chr in
  let mail =
    Mail.make ~from:one ~to_:[ other; one ] ~cc:[ other ] ~bcc:[ one ] ~reply_to:other ~subject:"Grüße" ~text:"Hallo" ~html:"<p>Hallo</p>"
      ~headers:[ ("X-Id", "7") ]
      ~attachments:[ { filename = "a.bin"; content_type = "application/octet-stream"; content } ]
      ()
  in
  let kept = mail_to_bson mail in
  Hunt_unit.check "the same" (mail_of_bson kept = mail);
  let rec texts = function B.String s -> [ s ] | B.Document fields -> List.concat_map (fun (_, v) -> texts v) fields | B.Array l -> List.concat_map texts l | _ -> [] in
  Hunt_unit.check "every text in it is one, or a mongod refuses it" (List.for_all String.is_valid_utf_8 (texts kept))

(* ---- the bridge ---- *)

(* [install ()] registers the outbox's mail deliverer ([Mail.deliver]: the ambient transport plus the dev
   mailbox tee — no re-defer) and the deferred-send gate. A transport [Error] RAISES so the outbox
   retries. A few go beside each other, which a mail server takes, and a large one holds up none of the others. *)
let install () =
  Outbox.register ~kind:"mail" ~at_once:4 (fun ~id:_ payload ->
      match Mail.deliver (mail_of_bson payload) with Ok () -> () | Error e -> failwith (Mail.string_of_error e));
  Mail.set_deferred_send (fun ~later m ->
      if (later && Fennec_data.is_there ()) || Burrow_db.in_transaction () || Workflow.in_effect () then (
        Outbox.enqueue ~kind:"mail" ~payload:(mail_to_bson m);
        true)
      else false)

let%test_unit "a mail of a workflow or of a reaction waits for the outbox, and any other one goes at once" =
  Hunt_unit.with_env [ ("MONGO_URL", ":memory:") ] @@ fun () ->
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  Fennec_data.open_on sw;
  Outbox.reset ();
  install ();
  Fun.protect ~finally:(fun () -> Outbox.reset (); Mail.set_deferred_send (fun ~later:_ _ -> false)) @@ fun () ->
  let transport, captured = Mail.capture () in
  Mail.set_transport transport;
  let mail subject = Mail.make ~from:(Mail.Address.v "a@x.com") ~to_:[ Mail.Address.v "b@x.com" ] ~subject ~text:"hi" () in
  let send subject = ignore (Mail.send (mail subject)) and sent () = List.sort compare (List.map (fun (m : Mail.t) -> m.subject) (captured ())) in
  let worker () = Outbox.tick ~clock:(Eio.Stdenv.clock env) (Fennec_data.collection ~name:Outbox.coll_name ()) in
  send "1 direct";
  Hunt_unit.check "at once" (sent () = [ "1 direct" ]);
  Burrow_db.transaction (fun () -> send "2 body");
  Workflow.exec ~name:"w" ~befores:[] ~afters:[ (fun () -> send "3 reaction") ] () ignore;
  ignore (Mail.send_later (mail "4 later"));
  Hunt_unit.check "it raised" (Hunt_unit.raised (fun () -> Burrow_db.transaction (fun () -> send "ghost"; raise Exit)) = Some Exit);
  Hunt_unit.check "these wait" (sent () = [ "1 direct" ]);
  worker ();
  Hunt_unit.check "and then all but the one of the workflow that raised" (sent () = [ "1 direct"; "2 body"; "3 reaction"; "4 later" ])
