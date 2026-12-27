type t = { it : Spawn.t; gate : string; shut : Unix.file_descr (* it waits as long as this is open *); reads : (string * (float * int)) list }

let stamp file = match Unix.stat file with { st_mtime; st_ino; _ } -> (st_mtime, st_ino) | exception Unix.Unix_error _ -> (0., 0)
let remove file = try Unix.unlink file with Unix.Unix_error _ -> ()

let start ~folder ~gate ~reads words =
  let reads = List.map (fun file -> (file, stamp file)) reads in
  try
    remove gate;
    (* a pipe with a name of its own would keep whoever opens it too late *)
    Unix.symlink "/dev/fd/0" gate;
    let input, shut = Unix.pipe ~cloexec:true () in
    match Fun.protect ~finally:(fun () -> Unix.close input) (fun () -> Spawn.start ~folder ~settings:[] ~input words) with
    | it -> Some { it; gate; shut; reads }
    | exception why -> Unix.close shut; raise why
  with Unix.Unix_error _ -> remove gate; None

let is_good t =
  let has_ended = match Unix.select [ t.it.ear ] [] [] 0. with [], _, _ -> false | _ -> true | exception Unix.Unix_error _ -> true in
  (not has_ended) && List.for_all (fun (file, was) -> stamp file = was) t.reads

let go t = Unix.close t.shut; t.it
let close t = Spawn.kill t.it; Unix.close t.shut; remove t.gate

let%test_unit "it waits, does what it is told then, and is good for what it has read [budget 3s: starts programs]" =
  Hunt_unit.with_files [ ("shapes", "one"); ("gate-of-none", "") ] @@ fun folder ->
  let at = Filename.concat folder in
  let start () = Option.get (start ~folder ~gate:(at "gate") ~reads:[ at "shapes" ] [ "/bin/sh"; "-c"; "read x < gate; cat in > out" ]) in
  let one = start () in
  Hunt_unit.check "it waits" (is_good one && not (Sys.file_exists (at "out")));
  Out_channel.with_open_bin (at "in") (fun file -> output_string file "text");
  let it = go one in
  Hunt_unit.check "it went on" (Spawn.reap it = WEXITED 0 && In_channel.with_open_bin (at "out") In_channel.input_all = "text");
  Unix.close it.ear;
  let other = start () in
  Unix.unlink (at "shapes");
  Hunt_unit.check "it has read something else" (not (is_good other));
  close other;
  Hunt_unit.check "nothing is left" (not (Array.mem "gate" (Sys.readdir folder)))
