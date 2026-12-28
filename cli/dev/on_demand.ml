(* See on_demand.mli. *)

module Journal = Fennec_fastlane.Journal

let ( / ) = Filename.concat
let stopped ~root = Journal.dir_of ~root / "stopped"
let output ~root = Journal.dir_of ~root / "output.txt"
let read file = try Some (In_channel.with_open_bin file In_channel.input_all) with Sys_error _ -> None

let write file text =
  try
    Scaffold.mkdir_p (Filename.dirname file);
    Out_channel.with_open_bin file (fun out -> output_string out text)
  with Sys_error _ | Unix.Unix_error _ -> ()

let stays_ended ~root = write (stopped ~root) ""
let could_not = "could not start"
let leaves_word ~root = at_exit (fun () -> if not (Ending.has_begun ()) then write (stopped ~root) could_not)

(* A lock of the kernel's is gone with its process, however that ends. It is not closed, for that would give it back. *)
let lock ~root =
  let file = root / "_build" / ".fennec_dev.lock" in
  Scaffold.mkdir_p (Filename.dirname file);
  Unix.openfile file [ O_RDWR; O_CREAT; O_CLOEXEC ] 0o644

(* the one that this process has *)
let held = ref None
let goes_on () = Option.iter Unix.clear_close_on_exec !held

let is_locked fd = match Unix.lockf fd F_TLOCK 0 with () -> true | exception Unix.Unix_error ((EAGAIN | EACCES), _, _) -> false
let is_only_one ~root = let fd = lock ~root in let is = is_locked fd in if is then held := Some fd; is

let takes_over ~root =
  (try Sys.remove (stopped ~root) with Sys_error _ -> ());
  let fd = lock ~root in
  (* one that has only just begun has no record yet by which it could be told *)
  let rec wait left = if (not (is_locked fd)) && left > 0 then (Command.sleep 0.05; if left mod 20 = 0 then Pidfile.reap_stale ~cwd:root; wait (left - 1)) in
  wait 100;
  held := Some fd

let longest = 3600.
let is_over ~last ~now = now -. last > longest

let last_words ~root =
  let lines = List.filter (fun line -> String.trim line <> "") (String.split_on_char '\n' (Option.value (read (output ~root)) ~default:"")) in
  String.concat "\n" (List.filteri (fun i _ -> i >= List.length lines - 6) lines)

let launch ~root ~home =
  let file = output ~root in
  Scaffold.mkdir_p (Filename.dirname file);
  match Unix.fork () with
  | 0 -> (
    (* of a session of its own: a harness ends what its hook has started, and a terminal what runs in it *)
    try
      ignore (Unix.setsid ());
      Unix.chdir home;
      let nothing = Unix.openfile "/dev/null" [ O_RDONLY ] 0 and out = Unix.openfile file [ O_WRONLY; O_CREAT; O_TRUNC ] 0o644 in
      Unix.dup2 ~cloexec:false nothing Unix.stdin;
      Unix.dup2 ~cloexec:false out Unix.stdout;
      Unix.dup2 ~cloexec:false out Unix.stderr;
      Unix.execv Sys.executable_name [| Fennec_fastlane.Harness.absolute_exe (); "dev"; "--until-idle" |]
    with _ -> Unix._exit 1)
  | _ -> ()

let start ~root ~files =
  match List.find_map (fun file -> App.around ~root (Filename.dirname (root / file))) files with
  | None -> ""
  | Some home -> (
    match read (stopped ~root) with
    | Some why when why = could_not ->
      stays_ended ~root;
      Printf.sprintf "`fennec dev` could not start for this project, so edits are not checked:\n%s\nOnce that is repaired, start it with `fennec dev` in the background." (last_words ~root)
    | Some _ -> ""
    | None ->
      launch ~root ~home;
      "`fennec dev` has been started for this app and builds it for the first time. From then on what your edits come to is told here.")

let%test "nothing is started for a file outside of an app, nor where a person has ended it, and why it could not is told once" =
  Hunt_unit.with_files [ ("app/dune", "(include .fennec/app.dune)\n"); ("app/a.ml", ""); ("lib/b.ml", "") ] (fun root ->
      let outside = start ~root ~files:[ "lib/b.ml" ] and nobody = start ~root ~files:[] in
      stays_ended ~root;
      let ended = start ~root ~files:[ "app/a.ml" ] in
      write (output ~root) "one\n\nport 4000 is held\n";
      write (stopped ~root) could_not;
      let why = start ~root ~files:[ "app/a.ml" ] in
      outside = "" && nobody = "" && ended = "" && Hunt_unit.contains why "one\nport 4000 is held\n" && start ~root ~files:[ "app/a.ml" ] = "")
