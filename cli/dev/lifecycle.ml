(* See lifecycle.mli. The occasional-use DX helpers behind `fennec clean [--db]`: drop build artifacts,
   and — opt-in — reset the dev database.

   The load-bearing invariant (do not break it): the DEV database and any TEST/e2e database live in
   DISJOINT places. The dev DB is only ever [.fennec/db/<port>] (set by {!Dev_db.ensure_dev}, i.e. the
   `fennec dev` path); `fennec test` grounds its DB at [:memory:] or a per-scenario temp dir with a
   per-suite [fennec_test_<port>] name. So a `clean --db` reset here can NEVER touch a test DB, and a
   test run can never touch the dev DB. Build artifacts ([_build/…]) are a third, separate concern. *)


(* recursive delete, best-effort (already-gone is success) *)
let rec rm_rf path =
  match Unix.lstat path with
  | exception _ -> ()
  | { Unix.st_kind = Unix.S_DIR; _ } ->
    Array.iter (fun e -> rm_rf (Filename.concat path e)) (try Sys.readdir path with _ -> [||]);
    (try Unix.rmdir path with _ -> ())
  | _ -> (try Sys.remove path with _ -> ())

let dir_exists p = match Unix.stat p with exception _ -> false | s -> s.Unix.st_kind = Unix.S_DIR

(* The gate before [wipe], and its exit code. [--force] bypasses; a TTY prompts; a NON-tty (CI) without
   [--force] REFUSES — so a CI step can never silently wipe data, it must opt in with [--force]. *)
let confirmed ~force msg wipe =
  if force then wipe ()
  else if not (Unix.isatty Unix.stdin) then (
    Printf.eprintf "fennec clean: %s\n  refusing without a TTY — re-run with --force to proceed.\n%!" msg;
    1)
  else begin
    Printf.printf "fennec clean: %s [y/N] " msg;
    flush stdout;
    match String.lowercase_ascii (String.trim (try input_line stdin with End_of_file -> "")) with
    | "y" | "yes" -> wipe ()
    | _ -> Printf.printf "  skipped.\n%!"; 0
  end

let nothing_to_wipe why = Printf.printf "  %s\n%!" why; 0
let wiped what = Printf.printf "  wiped %s\n%!" what; 0

(* The files of a database, and its folder if that is empty then. The folder is one that somebody has named: nothing else in it,
   or beside it, is ours. *)
let database_files = [ "data.mdb"; "lock.mdb"; "sync.mdb" ]

let remove_database dir =
  match List.iter (fun file -> if Sys.file_exists file then Sys.remove file) (List.map (Filename.concat dir) database_files) with
  | () -> (try Unix.rmdir dir with Unix.Unix_error _ -> ()); wiped (dir ^ ".")
  | exception Sys_error why -> Printf.eprintf "  could not wipe %s\n%!" why; 1

(* Reset the DEV database — never a test DB — and say how it went by the exit code. Branches on the
   resolved backend (reads MONGO_URL from the env, exactly as `fennec dev` does), so it targets the same
   DB the dev loop would use. *)
let wipe_dev_db ~root ~force () =
  match Fennec_address.current () with
  | At Memory -> nothing_to_wipe "dev database is :memory: (ephemeral) — nothing to wipe."
  | Missing why when Fennec_address.is_set () -> Printf.eprintf "  %s\n%!" why; 1
  | Missing _ ->
    (* no MONGO_URL ⇒ the embedded default: every per-port dev DB under .fennec/db *)
    let dir = Filename.concat root ".fennec/db" in
    if not (dir_exists dir) then nothing_to_wipe (Printf.sprintf "no embedded dev database at %s." dir)
    else
      confirmed ~force (Printf.sprintf "wipe the embedded dev database at %s?" dir) (fun () ->
          rm_rf dir;
          wiped (dir ^ " — the next `fennec dev` re-seeds it."))
  | At (Burrow { dir; db; _ }) ->
    let dir = Filename.concat dir db in
    if not (Sys.file_exists (Filename.concat dir "data.mdb")) then nothing_to_wipe (Printf.sprintf "no burrow database at %s." dir)
    else confirmed ~force (Printf.sprintf "wipe the burrow database at %s?" dir) (fun () -> remove_database dir)
  | At (Mongo { uri; db }) ->
    (* external mongo: drop ONLY the dev database [db] — never the per-suite [fennec_test_*] DBs *)
    confirmed ~force (Printf.sprintf "DROP database %S on the external mongo at %s?" db uri) (fun () ->
        match
          Eio_main.run (fun _ ->
              Eio.Switch.run (fun sw -> Burrow_mongoc.Client.run (Burrow_mongoc.Client.connect ~sw uri) ~db [ ("dropDatabase", Burrow_core.Bson.int 1) ]))
        with
        | _ -> Printf.printf "  dropped database %S.\n%!" db; 0
        | exception e -> Printf.eprintf "  could not drop %S: %s\n%!" db (Printexc.to_string e); 1)

let clean ~root ~db ~force () =
  match Pidfile.running ~root with
  | Some pid ->
    Printf.eprintf "fennec clean: fennec dev is running here (process %d) and builds into what would be removed. Stop it first.\n%!" pid;
    1
  | None -> (
    (* all of _build, so also what `fennec dev` and `fennec release` have built in folders of their own. The dev database is not
       in it, and that is why it is not *)
    match Sys.command "dune clean" with
    | 0 ->
      Printf.printf "cleaned: _build is gone\n%!";
      if db then wipe_dev_db ~root ~force () else 0
    | code ->
      prerr_endline "fennec clean: dune could not clean, nothing was removed";
      code)

(* ──── tests ──── *)

let%test "rm_rf removes a tree and is idempotent" =
  let d = Filename.concat (Filename.get_temp_dir_name ()) ("fennec-lc-" ^ string_of_int (Unix.getpid ())) in
  (try Unix.mkdir d 0o755 with _ -> ());
  let f = Filename.concat d "x" in
  Out_channel.with_open_text f (fun oc -> output_string oc "hi");
  rm_rf d;
  (not (Sys.file_exists d)) && (rm_rf d; true) (* second call is a no-op, not an error *)

let%test "with --force nobody is asked" = confirmed ~force:true "anything" (fun () -> 7) = 7
