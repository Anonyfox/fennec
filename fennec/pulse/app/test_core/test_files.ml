(* Pulse.Files — GridFS over the ambient backend (MONGO_URL=:memory: under a real Eio switch): a file
   round-trips byte for byte across several chunks, its metadata reads back without the bytes, an
   empty file is a file, buckets keep kinds apart, delete removes it, and a put inside a rolled-back
   transaction leaves nothing behind. *)

let () = Unix.putenv "MONGO_URL" ":memory:"

module Pulse = Fennec_pulse_app

let check msg c = if c then Printf.printf "  ok: %s\n%!" msg else (Printf.printf "  FAIL: %s\n%!" msg; exit 1)

let () =
  Eio_main.run @@ fun _env ->
  Eio.Switch.run @@ fun sw ->
  Fennec_mongo_dynamic.Dynamic.set_switch sw;
  (* 600 KB of every byte value: three chunks (255 KiB each), binary-clean *)
  let big = String.init 600_000 (fun i -> Char.chr (i * 7 mod 256)) in
  let before = Unix.gettimeofday () in
  let id = Pulse.Files.put ~filename:"cv.pdf" ~content_type:"application/pdf" big in
  check "put returns an id" (id <> "");
  (match Pulse.Files.get id with
   | Some (f, bytes) ->
     check "the bytes round-trip across chunks" (bytes = big);
     check "metadata: filename, type, length" (f.filename = "cv.pdf" && f.content_type = "application/pdf" && f.length = 600_000);
     check "metadata: the upload time" (f.uploaded_at >= before -. 1.0 && f.uploaded_at <= Unix.gettimeofday () +. 1.0)
   | None -> check "get finds the file" false);
  check "stat reads the metadata alone" (match Pulse.Files.stat id with Some f -> f.id = id && f.length = 600_000 | None -> false);
  let empty = Pulse.Files.put ~filename:"empty.txt" "" in
  check "an empty file is a file" (match Pulse.Files.get empty with Some (f, b) -> b = "" && f.length = 0 && f.content_type = "application/octet-stream" | None -> false);
  let avatar = Pulse.Files.put ~bucket:"avatars" ~filename:"a.png" "png" in
  check "a bucket keeps its files apart" (Pulse.Files.get avatar = None && Pulse.Files.get ~bucket:"avatars" avatar <> None);
  Pulse.Files.delete id;
  check "delete removes the file" (Pulse.Files.get id = None && Pulse.Files.stat id = None);
  Pulse.Files.delete "000000000000000000000000";
  check "deleting an unknown id is a no-op" true;
  let ghost = ref "" in
  (try Pulse.transaction (fun () -> ghost := Pulse.Files.put ~filename:"ghost.txt" "boo"; failwith "boom") with Failure _ -> ());
  check "a put in a rolled-back transaction leaves nothing" (!ghost <> "" && Pulse.Files.get !ghost = None);
  print_endline "Pulse.Files: all checks passed"
