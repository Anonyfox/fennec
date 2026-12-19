(* `fennec dev` defaults the Mongo backend to the embedded engine. ensure_dev points MONGO_URL at a
   burrow:// URL with a loopback authority (so mongosh works) over a per-base-port directory when it is
   unset (no mongod), keeps parallel base ports isolated, moves the mongosh port off one another dev
   server holds, and leaves an explicit MONGO_URL untouched (real mongo / :memory: / burrow:// all win).
   The port probe is injected so the result never depends on what else runs on this machine. *)
module M = Fennec_dev.Mongo_rs

let () =
  let saved = Sys.getenv_opt "MONGO_URL" in
  Fun.protect
    ~finally:(fun () -> Unix.putenv "MONGO_URL" (Option.value saved ~default:""))
    (fun () ->
      (* unset -> burrow:// on loopback:27017 over a per-base-port dir UNDER .fennec/db (NOT _build, so
         `fennec clean` can't wipe it), db "fennec"; nothing to own (None) *)
      Unix.putenv "MONGO_URL" "";
      assert (Option.is_none (M.ensure_dev ~free:(fun _ -> true) ~root:"/tmp/fennec_evt" ~base_port:4000 ()));
      assert (
        Sys.getenv_opt "MONGO_URL"
        = Some "burrow://localhost:27017/tmp/fennec_evt/.fennec/db/4000/fennec");

      (* a different base port -> a different dir (so parallel dev / e2e instances stay isolated) *)
      Unix.putenv "MONGO_URL" "";
      ignore (M.ensure_dev ~free:(fun _ -> true) ~root:"/tmp/fennec_evt" ~base_port:4100 ());
      assert (
        Sys.getenv_opt "MONGO_URL"
        = Some "burrow://localhost:27017/tmp/fennec_evt/.fennec/db/4100/fennec");

      (* 27017 held by another dev server -> the next free port is advertised, never the taken one *)
      Unix.putenv "MONGO_URL" "";
      ignore (M.ensure_dev ~free:(fun p -> p <> 27017) ~root:"/tmp/fennec_evt" ~base_port:4000 ());
      assert (
        Sys.getenv_opt "MONGO_URL"
        = Some "burrow://localhost:27018/tmp/fennec_evt/.fennec/db/4000/fennec");

      (* every candidate held -> storage only (no authority), so no endpoint is promised *)
      Unix.putenv "MONGO_URL" "";
      ignore (M.ensure_dev ~free:(fun _ -> false) ~root:"/tmp/fennec_evt" ~base_port:4000 ());
      assert (Sys.getenv_opt "MONGO_URL" = Some "burrow:///tmp/fennec_evt/.fennec/db/4000/fennec");

      (* an explicit MONGO_URL always wins and is left untouched *)
      Unix.putenv "MONGO_URL" ":memory:";
      assert (Option.is_none (M.ensure_dev ~root:"/tmp/fennec_evt" ~base_port:5000 ()));
      assert (Sys.getenv_opt "MONGO_URL" = Some ":memory:"));
  print_string "mongo_rs ensure_dev (burrow:// default + per-port isolation + free mongosh port + explicit wins): OK\n"
