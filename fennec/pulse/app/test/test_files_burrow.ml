(* Pulse.Files inside a workflow on the embedded engine, which is what `fennec dev` runs: a put commits or rolls back with it, also
   the first one of a bucket. *)

let dir = Filename.concat (Filename.get_temp_dir_name ()) (Printf.sprintf "fennec-files-burrow-%d" (Unix.getpid ()))
let () = Unix.putenv "MONGO_URL" ("burrow://" ^ dir)

module Pulse = Fennec_pulse_app

let check msg c = if c then Printf.printf "  ok: %s\n%!" msg else (Printf.printf "  FAIL: %s\n%!" msg; exit 1)

let () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  Fennec_data.boot ~sw ~net:(Eio.Stdenv.net env) ();
  let id = Pulse.transaction (fun () -> Pulse.Files.put ~bucket:"cvs" ~filename:"cv.pdf" "%PDF-1.7 x") in
  check "a bucket takes a put inside a transaction" (match Pulse.Files.get ~bucket:"cvs" id with Some (_, b) -> b = "%PDF-1.7 x" | None -> false);
  let ghost = ref "" in
  (try Pulse.transaction (fun () -> ghost := Pulse.Files.put ~bucket:"cvs" ~filename:"g.txt" "boo"; failwith "boom") with Failure _ -> ());
  check "a rolled-back put leaves nothing" (!ghost <> "" && Pulse.Files.get ~bucket:"cvs" !ghost = None);
  let first = Pulse.transaction (fun () -> ignore (Pulse.Files.stat ~bucket:"cvs" id); Pulse.Files.put ~bucket:"avatars" ~filename:"a.png" "png") in
  check "a bucket can begin inside a transaction" (Pulse.Files.stat ~bucket:"avatars" first <> None);
  print_endline "Pulse.Files on burrow: all checks passed"
