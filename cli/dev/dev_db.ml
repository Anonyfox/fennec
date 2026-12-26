(* Which database an app has while it is developed: the one MONGO_URL names, else an embedded one under .fennec/db. *)

module Url = Burrow_core.Url

(* The embedded engine's data directory for a dev session. It lives at [.fennec/db/<port>] — gitignored,
   project-local, and crucially OUTSIDE [_build], so `fennec clean` / `dune clean` never wipe your dev
   data (only `fennec clean --db` does). Keyed by base port, so two `fennec dev` servers (or parallel
   instances) on different ports never share an LMDB map. This is NEVER where tests ground their DB
   (`fennec test` uses [:memory:] / a per-scenario temp dir), so a test run and a dev-DB reset cannot
   trip over each other. See {!Lifecycle} + docs/internal/CLI-INTEROP.md, "Data in development". *)
let dev_embedded_dir ~root ~base_port =
  Filename.concat root (Printf.sprintf ".fennec/db/%d" base_port)

(* Whether [port] can be bound on loopback right now. *)
let loopback_free port =
  let s = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Fun.protect ~finally:(fun () -> try Unix.close s with _ -> ())
    (fun () ->
      try Unix.setsockopt s Unix.SO_REUSEADDR true; Unix.bind s (Unix.ADDR_INET (Unix.inet_addr_loopback, port)); true
      with Unix.Unix_error _ -> false)

(* The mongosh port for this dev server: the official 27017 when it is free, else the first free one of
   the next ten. A second `fennec dev` (another app, another checkout) must never ADVERTISE a port
   another server holds — `mongosh` would quietly open that other app's data. None when all are taken:
   storage then runs without the side-channel endpoint and the banner says so. *)
let pick_wire_port ?(free = loopback_free) () =
  List.init 11 (fun i -> Url.default_port + i) |> List.find_opt free

let%test "the wire port is 27017 when free, the next free one when taken, none when all are" =
  pick_wire_port ~free:(fun _ -> true) () = Some 27017
  && pick_wire_port ~free:(fun p -> p > 27018) () = Some 27019
  && pick_wire_port ~free:(fun _ -> false) () = None

let said_by settings = Option.iter (Unix.putenv Fennec_address.variable) (List.assoc_opt Fennec_address.variable settings)

(* `fennec console` beside (or instead of) `fennec dev`: the SAME dev database — [.fennec/db/<port>] —
   but storage only: the dev server owns the mongosh endpoint, and a second process must never claim
   or advertise it. LMDB is multi-process safe, so what the console writes, the server reads. *)
let ensure_console ~root ~base_port =
  if not (Fennec_address.is_set ()) then
    Unix.putenv Fennec_address.variable (Fennec_address.on_disk (Filename.concat (dev_embedded_dir ~root ~base_port) Fennec_address.default_db))

let ensure_dev ?(free = loopback_free) ~root ~base_port () =
  if not (Fennec_address.is_set ()) then begin
    (* Default to the in-process embedded engine (Burrow): always available, nothing to install or carry
       around; reactive observe works via the engine's in-process change path. We generate a burrow://
       URL WITH a loopback authority on the official port, so the framework auto-opens an unauthenticated
       mongosh endpoint — `mongosh mongodb://localhost:27017` just works, with no dev special-case in the
       resolver. The path is absolute (db = "fennec"); a real mongod is still opt-in via an explicit
       MONGO_URL, and `fennec test --mongo` still launches one per suite. *)
    let path = Filename.concat (dev_embedded_dir ~root ~base_port) Fennec_address.default_db in
    Unix.putenv Fennec_address.variable (Fennec_address.on_disk ?port:(pick_wire_port ~free ()) path)
  end

let%test "an app without a database gets one on disk, for each port its own, and an address that is there stays" =
  let given ?free ?(url = "") base_port =
    Hunt_unit.with_env [ (Fennec_address.variable, url) ] (fun () -> ensure_dev ?free ~root:"/tmp/den" ~base_port (); Sys.getenv Fennec_address.variable)
  in
  let any _ = true and none _ = false in
  given ~free:any 4000 = "burrow://localhost:27017/tmp/den/.fennec/db/4000/fennec"
  && given ~free:any 4100 = "burrow://localhost:27017/tmp/den/.fennec/db/4100/fennec"
  && given ~free:(( <> ) 27017) 4000 = "burrow://localhost:27018/tmp/den/.fennec/db/4000/fennec"
  && given ~free:none 4000 = "burrow:///tmp/den/.fennec/db/4000/fennec"
  && given ~url:":memory:" 5000 = ":memory:"

(* a one-line summary of the resolved data backend (from MONGO_URL) for the dev ready banner *)
let summary () =
  match Fennec_address.current () with
  | At Memory -> Some ":memory: (in-memory)"
  | At (Burrow { endpoint = Some e; _ }) ->
    let host = if e.host = "0.0.0.0" then "localhost" else e.host in
    (* named, for the mongodb:// address is that of its port for mongosh, not of a mongod *)
    Some (Printf.sprintf "burrow (embedded, no mongod) · mongosh mongodb://%s:%d" host e.port)
  | At (Burrow { endpoint = None; _ }) -> Some "burrow (embedded, storage only)"
  | At (Mongo { uri; _ }) -> Some uri
  | Missing why -> Some why
