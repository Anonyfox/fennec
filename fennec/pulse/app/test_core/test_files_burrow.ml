(* Pulse.Files inside a workflow on the embedded engine (burrow — what `fennec dev` runs): a bucket the
   app DECLARED opens at boot, so a put inside a transaction commits (or rolls back) with it; an
   undeclared bucket first touched inside a transaction is refused with the fix in the message — never
   a hang, never a half-created bucket. *)

let dir = Filename.concat (Filename.get_temp_dir_name ()) (Printf.sprintf "fennec-files-burrow-%d" (Unix.getpid ()))
let () = Unix.putenv "MONGO_URL" ("burrow://" ^ dir)

module Pulse = Fennec_pulse_app

let check msg c = if c then Printf.printf "  ok: %s\n%!" msg else (Printf.printf "  FAIL: %s\n%!" msg; exit 1)

let contains hay needle =
  let n = String.length needle and h = String.length hay in
  let rec go i = i + n <= h && (String.sub hay i n = needle || go (i + 1)) in
  go 0

(* the app's module-level declaration, before boot — exactly where an app writes it *)
let () = Pulse.Files.declare "cvs"

let () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  Pulse.install ();
  Fennec_mongo_dynamic.boot ~sw ~net:(Eio.Stdenv.net env) ();
  let id = Pulse.transaction (fun () -> Pulse.Files.put ~bucket:"cvs" ~filename:"cv.pdf" "%PDF-1.7 x") in
  check "a declared bucket takes a put inside a transaction" (match Pulse.Files.get ~bucket:"cvs" id with Some (_, b) -> b = "%PDF-1.7 x" | None -> false);
  let ghost = ref "" in
  (try Pulse.transaction (fun () -> ghost := Pulse.Files.put ~bucket:"cvs" ~filename:"g.txt" "boo"; failwith "boom") with Failure _ -> ());
  check "a rolled-back put leaves nothing" (!ghost <> "" && Pulse.Files.get ~bucket:"cvs" !ghost = None);
  (* a real workflow reads before it writes — that joins the engine's transaction *)
  (match Pulse.transaction (fun () -> ignore (Pulse.Files.stat ~bucket:"cvs" id); Pulse.Files.put ~bucket:"avatars" ~filename:"a.png" "png") with
   | _ -> check "an undeclared bucket inside a transaction is refused" false
   | exception Failure msg ->
     check "an undeclared bucket inside a transaction is refused, naming the fix"
       (contains msg {|Pulse.Files.declare "avatars"|}));
  check "the same bucket outside a transaction just opens" (Pulse.Files.put ~bucket:"avatars" ~filename:"a.png" "png" <> "");
  Pulse.Files.declare "late";
  check "a bucket declared after boot opens at once (usable in a transaction)"
    (Pulse.transaction (fun () -> ignore (Pulse.Files.stat ~bucket:"cvs" id); Pulse.Files.put ~bucket:"late" ~filename:"l.txt" "l") <> "");
  print_endline "Pulse.Files on burrow: all checks passed"
