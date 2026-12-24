(* Commands as somebody types them, in the wrong place or by hand: what only the whole program shows. *)

module Command = Fennec_dev.Command

let failed = ref false
let check name ok = Printf.printf "  %s %s\n%!" (if ok then "ok  " else "FAIL") name; if not ok then failed := true

(* a program that waits for its input to end never ends here *)
let told_with_input_open argv =
  let input, _never_closed = Unix.pipe ~cloexec:true () and out, theirs = Unix.pipe ~cloexec:true () in
  let pid = Unix.create_process (List.hd argv) (Array.of_list argv) input theirs Unix.stderr in
  Unix.close theirs;
  let told =
    match Unix.select [ out ] [] [] 20. with
    | [], _, _ -> Unix.kill pid Sys.sigkill; "nothing for 20 s"
    | _ -> String.trim (In_channel.input_all (Unix.in_channel_of_descr out))
  in
  ignore (Unix.waitpid [] pid);
  told

let () =
  let fennec = Unix.realpath Sys.argv.(1) and dir = Unix.realpath (Filename.temp_dir "fennec-typed" "") in
  let refuses args saying =
    let ended = Command.run (fennec :: args) in
    let last = List.hd (List.rev (String.split_on_char '\n' (String.trim ended.err))) in
    if last <> saying then Printf.printf "    %s\n" ended.err;
    ended.status = WEXITED 1 && last = saying
  in
  Sys.chdir dir;
  let no_project = Result.get_error (Fennec_dev.Build_dir.here ()) in
  List.iter
    (fun args ->
      let command = String.concat " " args in
      check ("not in a project: fennec " ^ command) (refuses args (Printf.sprintf "fennec %s: %s" (List.hd args) no_project)))
    [ [ "dev" ]; [ "test" ]; [ "test"; "http" ]; [ "console" ]; [ "release" ]; [ "clean" ] ];
  Unix.putenv Fennec_address.variable "burrow://db/data/main";
  check "a mistake in the address of the database is told first" (refuses [ "dev" ] ("fennec dev: " ^ Option.get (Fennec_address.mistake ())));
  Unix.putenv Fennec_address.variable "";
  Unix.mkdir "locked" 0o500;
  Sys.chdir "locked";
  if Unix.getuid () <> 0 then
    check "a folder that cannot be written is told as that" (refuses [ "new"; "hare" ] (Printf.sprintf "fennec: %s/locked/hare: Permission denied" dir));
  Sys.chdir dir;
  check "fennec new wants a name that a package can have"
    (refuses [ "new"; "42" ]
       "fennec new: invalid project name \"42\" — use a directory-safe name (letters, digits, - or _, at least one letter)");
  check "fennec agent mark, typed by hand, waits for no input" (told_with_input_open [ fennec; "agent"; "mark"; "--dir"; dir ] = "0");
  (* a project with a dev database, and nobody there to say yes *)
  Out_channel.with_open_bin "dune-project" (fun out -> output_string out "(lang dune 3.0)\n");
  List.iter (fun part -> Unix.mkdir part 0o755) [ ".fennec"; ".fennec/db" ];
  check "a dev database that is kept is no success of fennec clean --db"
    (refuses [ "clean"; "--db" ] "  refusing without a TTY — re-run with --force to proceed." && Sys.file_exists ".fennec/db");
  check "with --force it goes" ((Command.run [ fennec; "clean"; "--db"; "--force" ]).status = WEXITED 0 && not (Sys.file_exists ".fennec/db"));
  Fennec_fastlane.Dirs.remove_tree dir;
  if !failed then exit 1
