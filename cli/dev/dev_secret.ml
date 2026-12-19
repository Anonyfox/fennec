(* The dev server's app secret ({!Paw.Secret}). Production requires [FENNEC_SECRET] (a server that
   signs anything refuses to boot without it); dev may run without one, but an ephemeral secret would log
   you out on EVERY backend restart — i.e. on every server edit. So [fennec dev] exports a stable per-project secret: random once,
   kept in [<root>/.fennec/secret] (0600, beside the dev DB, gitignored, never in [_build] so a clean
   keeps your session). An explicit [FENNEC_SECRET] (or the legacy [FENNEC_ACCOUNTS_SECRET]) always wins. *)

let env = "FENNEC_SECRET"
let path ~root = Filename.concat root (Filename.concat ".fennec" "secret")

let fresh () =
  let ic = open_in_bin "/dev/urandom" in
  let raw = Fun.protect ~finally:(fun () -> close_in_noerr ic) (fun () -> really_input_string ic 32) in
  String.concat "" (List.map (fun c -> Printf.sprintf "%02x" (Char.code c)) (List.of_seq (String.to_seq raw)))

(* the stored secret, or a new one written atomically (a racing second dev server keeps the winner's) *)
let load_or_create ~root =
  let file = path ~root in
  let read () = String.trim (In_channel.with_open_bin file In_channel.input_all) in
  match read () with
  | s when String.length s >= 16 -> s
  | _ | (exception Sys_error _) ->
    let dir = Filename.dirname file in
    (try Unix.mkdir dir 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ());
    let tmp = Printf.sprintf "%s.%d.tmp" file (Unix.getpid ()) in
    Out_channel.with_open_gen [ Open_wronly; Open_creat; Open_trunc; Open_binary ] 0o600 tmp (fun oc ->
        output_string oc (fresh ()));
    Unix.rename tmp file;
    read ()

let ensure ~root () =
  match (Sys.getenv_opt env, Sys.getenv_opt "FENNEC_ACCOUNTS_SECRET") with
  | None, None -> Unix.putenv env (load_or_create ~root)
  | _ -> ()

let%test "dev secret: created once (0600), then stable across calls" =
  let root = Filename.concat (Filename.get_temp_dir_name ()) (Printf.sprintf "fennec_secret_%d" (Unix.getpid ())) in
  Unix.mkdir root 0o755;
  let a = load_or_create ~root and b = load_or_create ~root in
  let perm = (Unix.stat (path ~root)).Unix.st_perm in
  Sys.remove (path ~root);
  Unix.rmdir (Filename.dirname (path ~root));
  Unix.rmdir root;
  a = b && String.length a >= 40 && perm = 0o600
