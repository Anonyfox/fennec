(* Process-hygiene + port-reclaim system tests for `fennec dev` (ported from no_leftovers.sh +
   reclaim.sh). Typed, deterministic (condition waits, never sleep-and-hope), contained (the whole
   process group is reaped on teardown — no orphans between scenarios).

   Authoring: just `let%system` scenarios. The harness context is typed — [Fennec_e2e.dev] spawns THIS app's
   `fennec dev`, [Fennec_e2e.server_bc] is the built server — so there are no FENNEC_* getenv lines. *)

module S = Hunt.System
let port = 4000

let%system "SIGKILL frees the port, restart binds, second reaps first, clean exit leaves nothing" = fun sb ->
  (* A — SIGKILL the supervisor (worst case: no cleanup handler runs); the port must free itself *)
  let s1 = Fennec_e2e.dev sb in
  Fennec_e2e.ready s1;
  S.check "port held while serving" (S.port_open port);
  S.signal s1 Sys.sigkill;   (* leader only — exercises fennec's OWN orphan safety net *)
  S.wait_until ~timeout:10.0 (fun () -> not (S.port_open port));
  S.check "port freed itself after SIGKILL" (not (S.port_open port));

  (* B — a fresh supervisor binds the freed port *)
  let s2 = Fennec_e2e.dev sb in
  Fennec_e2e.ready s2;
  S.check "fresh supervisor bound the port" (S.port_open port);

  (* C — a second supervisor reaps the first (single instance, no port fight) *)
  let s3 = Fennec_e2e.dev sb in
  Fennec_e2e.ready s3;
  S.wait_until ~timeout:10.0 (fun () -> not (S.alive s2));
  S.check "the previous supervisor was reaped by the new one" (not (S.alive s2));

  (* D — a clean shutdown (SIGINT) leaves nothing on the port *)
  S.signal s3 Sys.sigint;
  S.wait_until ~timeout:10.0 (fun () -> not (S.alive s3));
  S.wait_until ~timeout:10.0 (fun () -> not (S.port_open port));
  S.check "clean shutdown left nothing listening" (not (S.port_open port))

(* dune saves what it has built when it ends: one that is killed with the rest would take what the edit made for current,
   now and at every later start *)
let%system "killed between an edit and its undoing, the next start serves what the source says" = fun sb ->
  let page = Filename.concat (Fennec_e2e.app_dir ()) "web/apps/main/index.mlx" in
  let written = "Welcome to the Fennec site" and undone = "in no source any more" in
  let dev = Fennec_e2e.dev sb in
  Fennec_e2e.ready dev;
  S.with_edit sb page (fun text -> String.concat undone (Str.split_delim (Str.regexp_string written) text)) (fun () ->
      S.wait_output dev ~timeout:60. "index.mlx";
      Unix.kill (- S.pid dev) Sys.sigkill);
  let next = Fennec_e2e.dev sb in
  Fennec_e2e.ready next;
  let shown = (S.request 4001 "/").body in
  S.check "the page is the one that is written" (S.contains shown written && not (S.contains shown undone))

let%system "fennec clean takes no build away from a running fennec dev" = fun sb ->
  let dev = Fennec_e2e.dev sb in
  Fennec_e2e.ready dev;
  let said = S.refuse sb ~cwd:(Fennec_e2e.app_dir ()) ~code:1 [ Fennec_e2e.fennec (); "clean" ] in
  S.check "it says what is in the way" (S.contains said "fennec dev is running here")

let%system "a leftover of our own server is auto-reclaimed" = fun sb ->
  let server_bc = match Fennec_e2e.server_bc () with Some b -> b | None -> failwith "FENNEC_SERVER_BC not set by the harness" in
  (* a stray copy of OUR server holds :4000. Give it a backend (MONGO_URL): a bare server.bc — run
     without the `fennec dev` supervisor that normally sets it — fails hard on a missing MONGO_URL, so
     it would die on boot and never hold the port. [:memory:] boots instantly and leaves nothing behind
     when the reclaim SIGKILLs it. *)
  let leftover =
    S.spawn sb ~cwd:(Fennec_e2e.app_dir ()) ~env:[ ("FENNEC_ENV", "development"); ("MONGO_URL", ":memory:"); ("TMPDIR", S.dir sb) ] [ server_bc ]
  in
  S.wait_ready leftover ~port ();
  (* fennec dev starts; reaching "ready" means it bound the port — only possible by reclaiming the
     leftover that was holding it, which it does by SIGKILLing our own stray server *)
  let dev = Fennec_e2e.dev sb in
  Fennec_e2e.ready dev;
  S.wait_until ~timeout:5.0 (fun () -> not (S.alive leftover));
  S.check "the leftover server was killed (reclaimed)" (not (S.alive leftover));
  S.check "the port is now served by fennec dev" (S.port_open port)

let%system "a FOREIGN holder is named with a one-command fix, never killed, and any save tries again" = fun sb ->
  (* a non-fennec process holds the port *)
  let foreign = S.spawn sb [ "python3"; "-m"; "http.server"; string_of_int port; "--bind"; "127.0.0.1" ] in
  S.wait_ready foreign ~port ();
  let foreign_pid = S.pid foreign in
  let dev = Fennec_e2e.dev sb in
  S.wait_output dev ~timeout:180.0 "held by another process";
  S.check "the foreign process was NOT killed" (S.alive foreign);
  S.check "a one-command fix names the culprit" (S.contains (S.output dev) (Printf.sprintf "kill %d" foreign_pid));
  (* "then save any file to retry": dune has nothing to tell of a file that is as it was *)
  S.signal foreign Sys.sigterm;
  S.wait_until ~timeout:10. (fun () -> not (S.port_open port));
  S.with_edit sb (Filename.concat (Fennec_e2e.app_dir ()) "server.ml") Fun.id (fun () -> Fennec_e2e.ready ~timeout:30. dev);
  S.check "freed, a save without a change starts the server" ((S.request 4001 "/").status = 200)
