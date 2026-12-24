(* The effects outbox: tx-aware enqueue (atomic with a workflow — a rolled-back workflow sends nothing), a delivery that is claimed
   and happens once, what becomes of one that fails, and that a slow one holds up nobody else. In memory, or in the database that
   MONGO_URL names. *)

let () = if Sys.getenv_opt "MONGO_URL" = None then Unix.putenv "MONGO_URL" ":memory:"

module D = Fennec_mongo_dynamic.Dynamic
module Tx = Fennec_mongo_dynamic.Tx
module Outbox = Fennec_pulse_workflow.Outbox
module B = Bson

let check msg c = if c then Printf.printf "  ok: %s\n%!" msg else (Printf.printf "  FAIL: %s\n%!" msg; exit 1)
let tag p = Option.value (B.get_string p "tag") ~default:""
let payload t = B.doc [ ("tag", B.str t) ]

(* a clock that is set by hand, and wakes those who wait for a moment that has come *)
module By_hand = struct
  type t = { mutable now : float; moved : Eio.Condition.t }
  type time = float

  let now t = t.now
  let rec sleep_until t moment = if t.now < moment then (Eio.Condition.await_no_mutex t.moved; sleep_until t moment)
end

let hour = 3600.

(* the log has a line for each try that fails, and here are three days of them *)
let quietly f =
  let log = Unix.dup Unix.stderr and nowhere = Unix.openfile "/dev/null" [ O_WRONLY ] 0 in
  Unix.dup2 nowhere Unix.stderr;
  Unix.close nowhere;
  Fun.protect f ~finally:(fun () -> Unix.dup2 log Unix.stderr; Unix.close log)

let () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  D.set_switch sw;
  let hand = { By_hand.now = 1000.; moved = Eio.Condition.create () } in
  let clock : float Eio.Time.clock_ty Eio.Resource.t = Eio.Resource.T (hand, Eio.Time.Pi.clock (module By_hand)) in
  (* the workers go as far as they get, which takes a moment on a disk *)
  let on_disk = Sys.getenv "MONGO_URL" <> ":memory:" in
  let settle () = if on_disk then Eio.Time.sleep (Eio.Stdenv.clock env) 0.05 else for _ = 1 to 20 do Eio.Fiber.yield () done in
  let later seconds = hand.now <- hand.now +. seconds; Eio.Condition.broadcast hand.moved in
  let after seconds = later seconds; settle () in
  let coll = D.collection ~name:Outbox.coll_name () in
  let tick () = Outbox.tick ~clock coll in
  let owed () = List.map (fun intent -> Option.value (B.get_string intent "status") ~default:"") (D.find coll (Fennec_mongo_backend.query ())) in

  let delivered = ref [] in
  let deliver ~id:_ p = delivered := tag p :: !delivered in
  Outbox.reset ();
  Outbox.register ~kind:"test" deliver;

  (* 1. a committed workflow's effect delivers exactly once *)
  Tx.run (fun () -> Outbox.enqueue ~kind:"test" ~payload:(payload "a"));
  tick ();
  check "committed effect delivered" (!delivered = [ "a" ]);
  tick ();
  check "exactly-once: a second tick does not re-deliver" (!delivered = [ "a" ] && owed () = []);

  (* 2. a ROLLED-BACK workflow's effect is never delivered (enqueue joined the transaction) *)
  delivered := [];
  (try Tx.run (fun () -> Outbox.enqueue ~kind:"test" ~payload:(payload "ghost"); failwith "boom") with _ -> ());
  tick ();
  check "rolled-back effect never delivered (enqueue is atomic with the tx)" (!delivered = []);

  (* 3. a server that is away for a night gets what is owed to it when it is back *)
  let away = ref true and tries = ref 0 in
  Outbox.register ~kind:"away" (fun ~id p -> incr tries; if !away then failwith "nobody listens there" else deliver ~id p);
  Outbox.enqueue ~kind:"away" ~payload:(payload "m");
  tick ();
  check "a failed delivery is not lost and not delivered" (!delivered = [] && owed () = [ "pending" ]);
  later 1.;
  tick ();
  check "it is tried again a second later" (!tries = 2);
  tick ();
  check "and then not at once, but after two" (!tries = 2);
  quietly (fun () -> for _ = 1 to 10 * 360 do later 10.; tick () done);
  check (Printf.sprintf "in ten hours it was tried a few times, and not each second (%d)" !tries) (!tries > 15 && !tries < 30);
  away := false;
  later hour;
  tick ();
  check "retry delivers once the server is back" (!delivered = [ "m" ]);
  tick ();
  check "exactly-once after retry (no duplicate)" (!delivered = [ "m" ] && owed () = []);

  (* 4. what cannot be delivered for three days is not tried any more, and stays *)
  away := true;
  tries := 0;
  delivered := [];
  Outbox.enqueue ~kind:"away" ~payload:(payload "late");
  let began = hand.now and ended = ref 0. in
  quietly (fun () ->
      for _ = 1 to 4 * 24 * 6 do
        let before = !tries in
        later 600.; tick ();
        if !tries > before then ended := hand.now -. began
      done);
  check (Printf.sprintf "it was tried for three days (%.1f)" (!ended /. (24. *. hour))) (!ended > 71. *. hour && !ended < 74. *. hour);
  check "and is still there" (owed () = [ "failed" ]);
  let for_days days =
    Eio.Switch.run (fun sw ->
        Outbox.start ~sw ~clock;
        settle ();
        for _ = 1 to days do after 86_400. done)
  in
  for_days 28;
  check "for four weeks" (owed () = [ "failed" ]);
  away := false;
  ignore (D.update coll ~multi:true ~upsert:false (B.doc []) (B.doc [ ("$set", B.doc [ ("status", B.str "pending") ]) ]));
  tick ();
  check "who wants it to be sent after all can have that" (!delivered = [ "late" ] && owed () = []);
  ignore (D.insert coll (B.doc [ ("kind", B.str "away"); ("status", B.str "failed"); ("due", B.int (int_of_float hand.now)) ]));
  for_days 33;
  check "after thirty days it is gone" (owed () = []);

  (* 5. what is slow holds up no other kind; and of its own only as many as it does not allow at once *)
  Outbox.reset ();
  delivered := [];
  let gate, open_ = Eio.Promise.create () and begun = ref 0 in
  let slow ~id p = incr begun; Eio.Promise.await gate; deliver ~id p in
  Outbox.register ~kind:"test" deliver;
  Outbox.register ~kind:"slow" slow;
  Outbox.register ~kind:"beside" ~at_once:3 slow;
  Outbox.enqueue ~kind:"slow" ~payload:(payload "s1");
  Outbox.enqueue ~kind:"slow" ~payload:(payload "s2");
  Outbox.enqueue ~kind:"test" ~payload:(payload "quick");
  let ended, end_ = Eio.Promise.create () in
  let server () = Eio.Fiber.fork ~sw (fun () -> Eio.Switch.run (fun sw -> Outbox.start ~sw ~clock; Eio.Promise.await ended)); settle () in
  server ();
  check "beside a slow one all others go on" (!delivered = [ "quick" ]);
  check "one after the other, unless the kind allows more" (!begun = 1);
  Outbox.enqueue ~kind:"test" ~payload:(payload "later");
  for i = 1 to 5 do Outbox.enqueue ~kind:"beside" ~payload:(payload (Printf.sprintf "b%d" i)) done;
  after 1.;
  check "also those that come while it waits" (!delivered = [ "later"; "quick" ]);
  check "three beside each other" (!begun = 1 + 3);

  (* 6. what takes long stays claimed: another server takes the others, and none twice *)
  server ();
  check "another server takes those that wait" (!begun = 2 + 5);
  for _ = 1 to 15 do after 20. done;
  Eio.Promise.resolve open_ ();
  after 1.;
  check "nothing was delivered twice" (List.sort compare !delivered = [ "b1"; "b2"; "b3"; "b4"; "b5"; "later"; "quick"; "s1"; "s2" ] && owed () = []);
  Eio.Promise.resolve end_ ();
  settle ();

  (* 7. a server that dies while it delivers: another one does it, a minute later *)
  Outbox.reset ();
  delivered := [];
  let dies = ref true in
  Outbox.register ~kind:"test" (fun ~id p -> if !dies then Eio.Fiber.await_cancel () else deliver ~id p);
  Outbox.enqueue ~kind:"test" ~payload:(payload "orphan");
  Eio.Switch.run (fun sw -> Outbox.start ~sw ~clock; settle ());
  dies := false;
  tick ();
  check "it is still claimed" (!delivered = []);
  later 60.;
  tick ();
  check "and then it is due again" (!delivered = [ "orphan" ]);

  (* 8. what never comes to an end is given up, and tried again *)
  dies := true;
  Outbox.enqueue ~kind:"test" ~payload:(payload "stuck");
  Eio.Switch.run (fun sw ->
      Outbox.start ~sw ~clock;
      settle ();
      dies := false;
      for _ = 1 to 29 do after 20. done;
      check "a delivery that hangs has ten minutes" (!delivered = [ "orphan" ]);
      for _ = 1 to 2 do after 20. done);
  check "and then there is another one" (!delivered = [ "stuck"; "orphan" ]);

  (* An acknowledged effect runs, but the idle worker must let its owning switch finish. *)
  Outbox.enqueue ~kind:"test" ~payload:(payload "shutdown");
  Eio.Switch.run (fun sw -> Outbox.start ~sw ~clock; if on_disk then settle ());
  check "worker delivers and releases the switch" (List.mem "shutdown" !delivered);

  Printf.printf "all outbox tests passed\n%!"
