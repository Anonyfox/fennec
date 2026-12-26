(* Outbox — the transactional effects outbox: fire-and-forget effects (mail, webhooks, analytics — anything that ESCAPES the
   system) that reach a server also if it is away when they are owed. Userland never sees it; an effect verb (e.g. [Mail.send])
   calls {!enqueue}, and the rest is invisible machinery.

   How it holds:
   - **Enqueue is tx-aware.** {!enqueue} is a plain [Dynamic.insert] into [_fennec_outbox], so inside a
     workflow it joins the transaction — the intent commits or ROLLS BACK with the workflow (a raised
     workflow sends nothing). Outside one (a post-commit reaction) it is a direct durable insert.
   - **A worker CLAIMS, then delivers.** What is due is claimed by moving its [due] into the future, on the condition that it
     still is what was read: of several servers exactly one wins. The claim lasts a minute and is renewed for as long as the
     handler runs, so what a server was delivering when it died is due again soon, and what takes long is not delivered twice.
     On success the intent is deleted. Each kind has a worker of its own: a server that keeps the webhooks waiting holds up no mail.
   - **What fails is tried again** after 1, 2, 4 … seconds and then every hour, for three days. What could not be delivered by
     then stays, with the status "failed" and the reason.
   - **The intent id is the idempotency key.** The worker hands the handler the intent's [_id]; an
     external system dedups on it. So a crash AFTER delivery but BEFORE the delete (the intent is due again and redelivered) is
     a no-op there: exactly-once-effect = at-least-once-delivery + idempotent-handler. There is no true exactly-once delivery
     and we don't pretend otherwise. *)

module D = Fennec_data
module B = Bson

let coll_name = "_fennec_outbox"

type deliverer = { deliver : id:string -> B.t -> unit; at_once : int }

let deliverers : (string, deliverer) Hashtbl.t = Hashtbl.create 8
let register ~kind ?(at_once = 1) deliver = Hashtbl.replace deliverers kind { deliver; at_once }
let reset () = Hashtbl.clear deliverers

let id_to_string = function B.Object_id h -> h | B.String s -> s | other -> B.to_string other
let seconds clock = int_of_float (Eio.Time.now clock)
let tell fmt = Printf.ksprintf (Printf.eprintf "fennec: outbox: %s\n%!") fmt

(* enqueue a fire-and-forget effect. Tx-aware (see the header): atomic with a workflow's writes inside
   one, a direct durable insert outside. Returns nothing — the effect is owed, not awaited. *)
let enqueue ~kind ~(payload : B.t) : unit =
  let coll = D.collection ~name:coll_name () in
  ignore
    (D.insert coll
       (B.doc
          [ ("kind", B.str kind); ("payload", payload); ("status", B.str "pending"); ("attempts", B.int 0);
            ("at", B.int (int_of_float (Unix.time ()))) ]))

let pause ~after:tries = if tries > 12 then 3600 else 1 lsl (tries - 1)
let most_tries = 84 (* these are three days *)

let%test "it is tried again after seconds, then after hours, and for three days" =
  List.map (fun tries -> pause ~after:tries) [ 1; 2; 3; 12; 13; 80 ] = [ 1; 2; 4; 2048; 3600; 3600 ]
  && (let all = List.fold_left (fun all tries -> all + pause ~after:tries) 0 (List.init (most_tries - 1) succ) in all > 71 * 3600 && all < 74 * 3600)

let kept = 30 * 86_400 (* so long is known what was given up, in seconds *)
let claimed_for = 60
let longest = 600
let most = 16 (* are read at once *)

(* what was never tried has no [due] yet, and comes first *)
let due ~kind ~now =
  Burrow_core.Backend.query
    ~selector:(B.doc [ ("kind", B.str kind); ("status", B.str "pending"); ("due", B.doc [ ("$not", B.doc [ ("$gt", B.int now) ]) ]) ])
    ~sort:(B.doc [ ("due", B.int 1) ]) ~limit:most ()

let deliver ~clock coll ~kind (one : deliverer) intent =
  let _id = Option.get (B.get intent "_id") in
  let id = id_to_string _id in
  let mine = ref (Option.value (B.get intent "due") ~default:B.Null) in
  (* only as long as the claim is ours *)
  let change ?(more = []) ~due fields =
    let still = B.doc [ ("_id", _id); ("status", B.str "pending"); ("due", !mine) ] and due = B.int due in
    let ours = D.update coll ~multi:false ~upsert:false still (B.doc (("$set", B.doc (("due", due) :: fields)) :: more)) = 1 in
    if ours then mine := due;
    ours
  in
  let claim () = change ~due:(seconds clock + claimed_for) [] in
  let hold () =
    for _ = 1 to 3 * longest / claimed_for do
      Eio.Time.sleep clock (float claimed_for /. 3.);
      try ignore (claim ()) with Eio.Cancel.Cancelled _ as e -> raise e | _ -> ()
    done;
    failwith (Printf.sprintf "it did not come to an end within %d minutes" (longest / 60))
  in
  if claim () then
    Underway.during @@ fun () ->
    match Eio.Fiber.first (fun () -> one.deliver ~id (Option.value ~default:(B.Document []) (B.get intent "payload"))) hold with
    | () -> ignore (D.remove coll (B.doc [ ("_id", _id) ]))
    | exception (Eio.Cancel.Cancelled _ as e) -> raise e
    | exception e ->
      let why = match e with Failure why -> why | e -> Printexc.to_string e in
      let tries = 1 + Option.value ~default:0 (B.get_int intent "attempts") and now = seconds clock in
      if tries < most_tries then begin
        let pause = pause ~after:tries in
        ignore (change ~due:(now + pause) [ ("why", B.str why) ] ~more:[ ("$inc", B.doc [ ("attempts", B.int 1) ]) ]);
        tell "%s %s could not be delivered: %s. The next try is in %s." kind id why
          (if pause < 120 then Printf.sprintf "%d s" pause else Printf.sprintf "%d min" (pause / 60))
      end
      else begin
        ignore (change ~due:now [ ("status", B.str "failed"); ("attempts", B.int 0); ("why", B.str why) ]);
        tell "%s %s could not be delivered for three days, and is not tried any more: %s. It stays in %s for %d days: with the status \"pending\" it is sent after all."
          kind id why coll_name (kept / 86_400)
      end

(* All that is due of a kind, as many at once as it allows; [fork] runs what delivers one. The number of them. *)
let pass ~clock coll ~kind (one : deliverer) ~free ~fork =
  let due = D.find coll (due ~kind ~now:(seconds clock)) in
  List.iter
    (fun intent ->
      Eio.Semaphore.acquire free;
      fork @@ fun () ->
      Fun.protect ~finally:(fun () -> Eio.Semaphore.release free) @@ fun () ->
      try deliver ~clock coll ~kind one intent with
      | Eio.Cancel.Cancelled _ as e -> raise e
      | e ->
        (* the database does not take it: it is of no use to go on at once *)
        tell "%s: %s" kind (Printexc.to_string e);
        Eio.Time.sleep clock 1.)
    due;
  List.length due

let tick ~clock coll =
  Eio.Switch.run @@ fun sw ->
  Hashtbl.iter (fun kind one -> ignore (pass ~clock coll ~kind one ~free:(Eio.Semaphore.make one.at_once) ~fork:(Eio.Fiber.fork ~sw))) deliverers

(* ---- the resident worker fibers ---------------------------------------------------------------- *)

let outbox_coll () = D.collection ~name:coll_name ()

(* the intent collection exists from boot: [enqueue]'s home is INSIDE a workflow's transaction (a
   Mail.send in a workflow body), where the embedded backend cannot create a collection *)
let () =
  Fennec_data.on_boot (fun () ->
      let one = B.int 1 in
      D.ensure_index (outbox_coll ()) ~name:"due" ~keys:(B.doc [ ("kind", one); ("status", one); ("due", one) ]) ~unique:false ~sparse:false)

let start ~sw ~clock =
  let daemon f = Eio.Fiber.fork_daemon ~sw (fun () -> f (); `Stop_daemon) in
  let work kind one () =
    let free = Eio.Semaphore.make one.at_once in
    let rec go_on () =
      if Underway.is_ending () then () else
      let found = try pass ~clock (outbox_coll ()) ~kind one ~free ~fork:daemon with Eio.Cancel.Cancelled _ as e -> raise e | _ -> 0 in
      if found < most then Eio.Time.sleep clock 1.;
      go_on ()
    in
    go_on ()
  in
  let rec forget () =
    let known = B.doc [ ("$lt", B.int (seconds clock - kept)) ] in
    (try ignore (D.remove (outbox_coll ()) (B.doc [ ("status", B.str "failed"); ("due", known) ])) with Eio.Cancel.Cancelled _ as e -> raise e | _ -> ());
    Eio.Time.sleep clock 86_400.;
    forget ()
  in
  Hashtbl.iter (fun kind one -> daemon (work kind one)) deliverers;
  daemon forget

(* A server whose clock is set by hand, and what it owes and has delivered. *)
module%fixture Post = struct
  type t = { hand : Hand_clock.By_hand.t; clock : float Eio.Time.clock_ty Eio.Resource.t; coll : D.collection; mutable delivered : string list }

  let owe kind text = enqueue ~kind ~payload:(B.str text)
  let deliver t ~id:_ payload = t.delivered <- B.to_string payload :: t.delivered
  let has t texts = List.sort compare t.delivered = List.sort compare (List.map (fun text -> B.to_string (B.str text)) texts)
  let tick t = tick ~clock:t.clock t.coll
  let states t = List.map (fun intent -> Option.value (B.get_string intent "status") ~default:"") (D.find t.coll (Burrow_core.Backend.query ()))
  let start t ~sw = start ~sw ~clock:t.clock

  let run f =
    Hand_clock.serving @@ fun sw ->
    reset ();
    let hand = Hand_clock.make 1000. in
    let t = { hand; clock = Hand_clock.clock hand; coll = outbox_coll (); delivered = [] } in
    ignore (D.remove t.coll (B.doc []));
    f t sw
end

let%test_unit "what a workflow owes is delivered once, and nothing of one that raised" =
  Post.run @@ fun t _sw ->
  register ~kind:"test" (Post.deliver t);
  Burrow_db.transaction (fun () -> Post.owe "test" "a");
  Hunt_unit.check "it raised" (Hunt_unit.raised (fun () -> Burrow_db.transaction (fun () -> Post.owe "test" "ghost"; raise Exit)) = Some Exit);
  Post.tick t;
  Post.tick t;
  Hunt_unit.check "once" (Post.has t [ "a" ] && Post.states t = [])

let%test_unit "what cannot be delivered is tried again, less and less often, until it can" =
  Post.run @@ fun t _sw ->
  let away = ref true and tries = ref 0 in
  register ~kind:"away" (fun ~id p -> incr tries; if !away then failwith "nobody listens there" else Post.deliver t ~id p);
  Post.owe "away" "m";
  Post.tick t;
  Hunt_unit.check "it is not lost" (Post.has t [] && Post.states t = [ "pending" ]);
  Hand_clock.later t.hand 1.;
  Post.tick t;
  Post.tick t;
  Hunt_unit.check "again a second later, and then not at once" (!tries = 2);
  for _ = 1 to 120 do Hand_clock.later t.hand 60.; Post.tick t done;
  Hunt_unit.check "in two hours a few times" (!tries > 8 && !tries < 15);
  away := false;
  Hand_clock.later t.hand 7200.;
  Post.tick t;
  Post.tick t;
  Hunt_unit.check "once the server is back" (Post.has t [ "m" ] && Post.states t = [])

let%test_unit "what cannot be delivered for three days is not tried any more, and is known for thirty more" =
  Post.run @@ fun t _sw ->
  let away = ref true in
  register ~kind:"away" (fun ~id p -> if !away then failwith "nobody listens there" else Post.deliver t ~id p);
  Post.owe "away" "late";
  Post.tick t;
  let set fields = ignore (D.update t.coll ~multi:true ~upsert:false (B.doc []) (B.doc [ ("$set", B.doc fields) ])) in
  set [ ("attempts", B.int (most_tries - 1)) ];
  Hand_clock.later t.hand 7200.;
  Post.tick t;
  Hunt_unit.check "it is given up" (Post.states t = [ "failed" ]);
  let for_days days = Eio.Switch.run (fun sw -> Post.start t ~sw; Hand_clock.settle (); for _ = 1 to days do Hand_clock.after t.hand 86_400. done) in
  for_days 28;
  Hunt_unit.check "and still there after four weeks" (Post.states t = [ "failed" ]);
  away := false;
  set [ ("status", B.str "pending") ];
  Post.tick t;
  Hunt_unit.check "who wants it to be sent after all can have that" (Post.has t [ "late" ] && Post.states t = []);
  ignore (D.insert t.coll (B.doc [ ("kind", B.str "away"); ("status", B.str "failed"); ("due", B.int (seconds t.clock)) ]));
  for_days 33;
  Hunt_unit.check "after thirty days it is gone" (Post.states t = [])

let%test_unit "what takes long holds up no other kind, and no server delivers what another one is at" =
  Post.run @@ fun t sw ->
  let gate, open_ = Eio.Promise.create () and begun = ref 0 in
  let slow ~id p = incr begun; Eio.Promise.await gate; Post.deliver t ~id p in
  register ~kind:"test" (Post.deliver t);
  register ~kind:"slow" slow;
  register ~kind:"beside" ~at_once:3 slow;
  Post.owe "slow" "s1";
  Post.owe "slow" "s2";
  Post.owe "test" "quick";
  let ended, end_ = Eio.Promise.create () in
  let server () = Eio.Fiber.fork ~sw (fun () -> Eio.Switch.run (fun sw -> Post.start t ~sw; Eio.Promise.await ended)); Hand_clock.settle () in
  server ();
  Hunt_unit.check "all others go on" (Post.has t [ "quick" ]);
  Hunt_unit.check "one after the other, unless the kind allows more" (!begun = 1);
  Post.owe "test" "later";
  let many = List.init 5 (Printf.sprintf "b%d") in
  List.iter (Post.owe "beside") many;
  Hand_clock.after t.hand 1.;
  Hunt_unit.check "also those that come while it waits" (Post.has t [ "quick"; "later" ]);
  Hunt_unit.check "three beside each other" (!begun = 1 + 3);
  server ();
  Hunt_unit.check "another server takes those that wait" (!begun = 2 + 5);
  for _ = 1 to 15 do Hand_clock.after t.hand 20. done;
  Eio.Promise.resolve open_ ();
  Hand_clock.after t.hand 1.;
  Hunt_unit.check "nothing twice" (Post.has t ([ "quick"; "later"; "s1"; "s2" ] @ many) && Post.states t = []);
  Eio.Promise.resolve end_ ();
  Hand_clock.settle ()

let%test_unit "what a server was at when it died is delivered by another one, a minute later" =
  Post.run @@ fun t _sw ->
  let dies = ref true in
  register ~kind:"test" (fun ~id p -> if !dies then Eio.Fiber.await_cancel () else Post.deliver t ~id p);
  Post.owe "test" "orphan";
  Eio.Switch.run (fun sw -> Post.start t ~sw; Hand_clock.settle ());
  dies := false;
  Post.tick t;
  Hunt_unit.check "it is still claimed" (Post.has t []);
  Hand_clock.later t.hand 60.;
  Post.tick t;
  Hunt_unit.check "and then it is due again" (Post.has t [ "orphan" ])

let%test_unit "a delivery that never ends has ten minutes, and then there is another one" =
  Post.run @@ fun t _sw ->
  let hangs = ref true in
  register ~kind:"test" (fun ~id p -> if !hangs then Eio.Fiber.await_cancel () else Post.deliver t ~id p);
  Post.owe "test" "stuck";
  Eio.Switch.run (fun sw ->
      Post.start t ~sw;
      Hand_clock.settle ();
      hangs := false;
      for _ = 1 to 29 do Hand_clock.after t.hand 20. done;
      Hunt_unit.check "not before" (Post.has t []);
      for _ = 1 to 2 do Hand_clock.after t.hand 20. done);
  Hunt_unit.check "then" (Post.has t [ "stuck" ])

let%test "the workers do not keep a server that ends" =
  Post.run @@ fun t _sw ->
  register ~kind:"test" (Post.deliver t);
  Post.owe "test" "last";
  Eio.Switch.run (fun sw -> Post.start t ~sw);
  Post.has t [ "last" ]
