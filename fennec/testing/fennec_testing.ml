(* The data layer under test: Fennec.serve's boot without the server, on a store that is gone when the
   program exits. *)

module Sift = Sift
module Bson = Bson
module Migration = Fennec_pulse_workflow.Migration

let rec remove path =
  match (Unix.lstat path).st_kind with
  | S_DIR ->
    Array.iter (fun f -> remove (Filename.concat path f)) (Sys.readdir path);
    Unix.rmdir path
  | _ -> Sys.remove path
  | exception Unix.Unix_error _ -> ()

let fresh_dir () =
  let exe = Filename.remove_extension (Filename.basename Sys.executable_name) in
  Filename.concat (Filename.get_temp_dir_name ()) (Printf.sprintf "fennec-%s-%d" exe (Unix.getpid ()))

let store ?db () =
  match db with
  | Some url -> url
  | None -> (
    match Sys.getenv_opt "FENNEC_TEST_DB" with
    | Some url when url <> "" -> url
    | _ ->
      let dir = fresh_dir () in
      (* at_exit, not a finally: a failed [check] exits from deep inside the run *)
      at_exit (fun () -> remove dir);
      "burrow://" ^ dir ^ "?nosync")

(* told of queries without an index by the embedded engine alone *)
let embedded = ref false
let run_migration = ref (fun (_ : string) -> failwith "Fennec_testing.migrate: only inside of Fennec_testing.run")
let sent : (unit -> Fennec_mail.t list) ref = ref (fun () -> [])

let run_env ?db f =
  let store = store ?db () in
  embedded := String.starts_with ~prefix:"burrow:" store;
  Unix.putenv "MONGO_URL" store;
  Unix.putenv "FENNEC_TEST" "1";
  Atomic.set Fennec_accounts.Accounts.Password.default_iterations 1000;
  (match Sys.getenv_opt "FENNEC_SECRET" with
   | Some s when s <> "" -> ()
   | _ -> Unix.putenv "FENNEC_SECRET" "fennec-testing-secret-not-for-production-0123456789");
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  Mirage_crypto_rng_unix.use_default ();
  Fennec_host.Surroundings.are (Eio.Stdenv.net env) (Eio.Stdenv.clock env);
  Fennec_data.boot ~sw ~net:(Eio.Stdenv.net env) ();
  let transport, all = Fennec_mail.capture () in
  Fennec_mail.set_transport transport;
  sent := all;
  let clock = Eio.Stdenv.clock env in
  Migration.at_start ~clock ~accept_newer:false;
  run_migration := (fun name -> match Migration.by_hand ~clock ~dry:false name with Ok _ -> () | Error why -> failwith why);
  f (env :> Eio_unix.Stdenv.base)

let run ?db f = run_env ?db (fun _ -> f ())

let check what cond =
  if cond then Printf.printf "  ok: %s\n%!" what
  else (
    Printf.printf "  FAIL: %s\n%!" what;
    exit 1)

let contains text part =
  let n = String.length part in
  let rec at i = i + n <= String.length text && (String.equal (String.sub text i n) part || at (i + 1)) in
  at 0

let raises f = match f () with _ -> None | exception e -> Some e
let missing f = raises f = Some Fur.Missing
let forbidden f = match raises f with Some (Fur.Forbidden _) -> true | _ -> false
let invalid f = match raises f with Some (Fur.Invalid _ | Sift.Invalid _) -> true | _ -> false

let refusal f =
  match raises f with
  | Some (Fur.Forbidden reason | Fur.Invalid { reason; _ }) -> Some reason
  | Some (Sift.Invalid errors) -> Some (Sift.errors_to_string errors)
  | _ -> None

let as_user user f =
  let before = !Rpc.answering in
  Rpc.answering := Some (fun name params -> Fennec_pulse_app.R.apply ~user_id:user name params);
  Fun.protect ~finally:(fun () -> Rpc.answering := before) (fun () -> Fur.Data.with_context (fun () -> Fennec_pulse_app.as_caller user (fun () -> Fur.peek (f ()))))

let call ?user f = match as_user user f with Some (Ok result) -> result | Some (Error (_, why)) -> failwith why | None -> failwith "Fennec_testing.call: this has called no method"
let sees ?user f = as_user user f

let scans f =
  if not !embedded then failwith "Fennec_testing.scans: only the embedded engine (burrow://) says which queries had no index";
  let seen = ref [] and before = !Burrow.Engine.on_scan in
  Burrow.Engine.on_scan := (fun name ~selector -> seen := (name ^ " " ^ Burrow_core.Ejson.to_string selector) :: !seen);
  Fun.protect ~finally:(fun () -> Burrow.Engine.on_scan := before) (fun () -> ignore (f ()));
  List.sort_uniq compare !seen

let store name documents = ignore (Fennec_data.insert_many (Fennec_data.collection ~name ()) documents)
let stored name = Fennec_data.find (Fennec_data.collection ~name ()) (Burrow_core.Backend.query ~sort:(Bson.doc [ ("_id", Bson.int 1) ]) ())
let migrate name = !run_migration name

let mails () = !sent ()

let mails_to who =
  List.filter (fun (m : Fennec_mail.t) -> List.exists (fun a -> Fennec_mail.Address.email a = who) m.to_) (mails ())
