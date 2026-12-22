(* See dev_assets.mli. *)

let quiet = 0.5
let written = 0.03

(* the directory the file would be in, or the nearest one above it that exists *)
let rec nearest dir = if Sys.file_exists dir then dir else nearest (Filename.dirname dir)

let await ~sleep ~root path =
  if Filename.extension path <> "" then begin
    let file = Filename.concat root path in
    let age path = Unix.gettimeofday () -. (Unix.stat path).Unix.st_mtime in
    let settled () =
      match age file with
      | age -> age > written || age < 0. (* a clock set back is no reason to wait *)
      | exception Unix.Unix_error _ -> (
        (* the directory may go between the two looks *)
        match age (nearest (Filename.dirname file)) with age -> age > quiet | exception Unix.Unix_error _ -> false)
    in
    let rec wait () = if not (settled ()) then (sleep 0.005; wait ()) in
    wait ()
  end

let%test_unit "a missing asset is waited for while its directory changes, a page never [budget 1500ms: waits out a quiet directory]" =
  let root = Filename.temp_dir "fennec-assets" "" in
  let file = Filename.concat root "main.js" in
  Fun.protect ~finally:(fun () -> (try Sys.remove file with Sys_error _ -> ()); Unix.rmdir root) (fun () ->
      let naps = ref 0 in
      let sleep s =
        incr naps;
        (* created on the third look, its content there on the sixth, as a copy in progress is *)
        if !naps = 3 || !naps = 6 then Out_channel.with_open_bin file (fun oc -> if !naps = 6 then output_string oc "js");
        Unix.sleepf s
      in
      await ~sleep ~root "/main.js";
      Hunt_unit.check "it was served whole" (In_channel.with_open_bin file In_channel.input_all = "js");
      naps := 7;
      await ~sleep ~root "/about";
      Hunt_unit.check "a page does not wait" (!naps = 7);
      Unix.utimes root 1. 1.;
      await ~sleep ~root "/none.js";
      Hunt_unit.check "nothing changes: missing at once" (!naps = 7))
