(* Cargo takes minutes, and every build folder of a checkout makes the archives for itself. A stand-in for Cargo writes down
   where it runs: build folders with the same sources meet in one place, where Cargo finds its work done. *)

let check name ok =
  Printf.printf "  %s %s\n%!" (if ok then "ok  " else "FAIL") name;
  if not ok then exit 1

let checkout = Unix.realpath (Filename.temp_dir "shared-cargo" "")
let script = Unix.realpath Sys.argv.(1)
let shell command = if Sys.command command <> 0 then check command false
let write path text = Out_channel.with_open_bin path (fun oc -> output_string oc text)
let read path = In_channel.with_open_bin path In_channel.input_all

let stand_in name does =
  let path = Filename.concat checkout name in
  write path ("#!/bin/sh\n" ^ does);
  Unix.chmod path 0o755

(* a build folder as dune fills it: where the rule runs, with a copy of the sources *)
let build_folder name source =
  let folder = Filename.concat checkout ("_build/" ^ name ^ "/buildkit") in
  shell (Printf.sprintf "mkdir -p %s/native/go %s/native/rust/src" folder folder);
  List.iter (fun f -> write (folder ^ "/native/rust/" ^ f) "") [ "Cargo.toml"; "Cargo.lock" ];
  write (folder ^ "/native/rust/src/lib.rs") source;
  folder

(* the archive that the script makes there, and the folder Cargo ran in *)
let built folder =
  shell (Printf.sprintf "cd %s && bash %s >/dev/null" folder script);
  (read (folder ^ "/libfennec_css.a"), String.trim (read (checkout ^ "/ran-in")))

let in_order folder = let names = Sys.readdir folder in Array.sort compare names; Array.to_list names

let () =
  stand_in "go" "";
  stand_in "cargo"
    (Printf.sprintf "pwd > %s/ran-in; to=${CARGO_TARGET_DIR:-target}/release; mkdir -p $to; cp src/lib.rs $to/libfennec_css.a" checkout);
  Unix.putenv "PATH" (checkout ^ ":" ^ Sys.getenv "PATH");
  let dunes = build_folder "default" "one" and loops = build_folder "fastdev.noindex/default" "one" in
  let archive, first = built dunes in
  let source = first ^ "/src/lib.rs" in
  Unix.utimes source 1. 1.;
  let again, second = built loops in
  let written = (Unix.stat source).Unix.st_mtime <> 1. in
  let changed, _ = built (build_folder "fastdev.noindex/default" "two") in
  let back, _ = built dunes in
  (* two at once: while the first one copies its sources, another one with the same does it all *)
  let slow = build_folder "default" "three" and fast = build_folder "fastdev.noindex/default" "three" in
  stand_in "cp" (Printf.sprintf "mkdir %s/begun 2>/dev/null && (cd %s && bash %s >/dev/null); exec /bin/cp \"$@\"" checkout fast script);
  let at_once, third = built slow in
  let folders = List.length (in_order (Filename.dirname third)) and files = in_order third in
  ignore (Sys.command ("rm -rf " ^ checkout));
  check "both compile in one place" (first = second);
  check "what lies there already is not written again: Cargo goes by the times of files" (not written);
  check "each has the archive of its own sources" ([ archive; again; changed; back; at_once ] = [ "one"; "one"; "two"; "one"; "three" ]);
  check "two that begin at once leave one copy" (folders = 4 && files = [ "Cargo.lock"; "Cargo.toml"; "src" ])
