(* `fennec console` as a script uses it: one phrase against the whole app, and the terminal's folder as it was. *)

module S = Hunt.System

let%system "a phrase is answered by the app, and nothing stays behind" = fun sb ->
  let temporary = Filename.concat (S.dir sb) "tmp" in
  Unix.mkdir temporary 0o755;
  let env = [ ("TMPDIR", temporary); ("MONGO_URL", "burrow://" ^ Filename.concat (S.dir sb) "db?nosync") ] in
  let console phrase = [ Fennec_e2e.fennec (); "console"; "--eval"; phrase ] in
  let said = S.succeed sb ~cwd:(Fennec_e2e.app_dir ()) ~env ~timeout:300. (console "Site_info.codec |> ignore; 6 * 7") in
  S.check "it is typed and evaluated" (S.contains said "- : int = 42");
  S.check "no socket, no log, no file of the app" (Sys.readdir temporary = [||])
