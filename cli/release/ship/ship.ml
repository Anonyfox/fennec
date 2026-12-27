(* The program `fennec` for this system, packed, and its checksum: what a release of Fennec hands out (.github/workflows/release.yml), and what prebuilt/ fetches.

     dune exec cli/release/ship/ship.exe DIR      writes DIR/fennec-<system>.gz and DIR/fennec-<system>.checksum *)

open Fennec_release

let fail why = prerr_endline ("ship: " ^ why); exit 1
let or_fail = function Ok it -> it | Error why -> fail why

let () =
  let folder = match Sys.argv with [| _; folder |] -> folder | _ -> fail "it wants the folder to write into" in
  let root = Sys.getcwd () in
  let workspace =
    match Static_link.prepare ~workspace:"release.workspace" ~root () with
    | Workspace file -> file
    | Skipped why -> fail why
  in
  or_fail (Build.run ~workspace ~root ~target:"cli/fennec.exe" ());
  let built_exe = Filename.concat (Fennec_dev.Build_dir.release_context_dir ~root) "cli/fennec.exe" in
  let name = "fennec-" ^ Fennec_prebuilt.System.name in
  let staged = or_fail (Stage.run ~built_exe ~outdir:folder ~name ~strip:true) in
  (match Portable.foreign ~exe:staged.path with [] -> () | foreign -> fail ("it needs what not every machine has: " ^ String.concat ", " foreign));
  if Sys.command (Filename.quote staged.path ^ " --version") <> 0 then fail "it does not start";
  let checksum = Digest.BLAKE256.(to_hex (file staged.path)) in
  Out_channel.with_open_bin (Filename.concat folder (name ^ ".checksum")) (fun file -> Printf.fprintf file "%s %s\n" Fennec_prebuilt.System.name checksum);
  (* without its name and time, so the same program is the same file *)
  if Sys.command ("gzip -9nf " ^ Filename.quote staged.path) <> 0 then fail "gzip did not pack it";
  Printf.printf "%s.gz: %.1f MB, %.1f MB unpacked\n" name (float (Unix.stat (staged.path ^ ".gz")).st_size /. 1e6) (float staged.bytes /. 1e6)
