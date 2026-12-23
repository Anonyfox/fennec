(* A program held by Lifeline: it ends in order when the one that started it is killed, and what it leaves tells how it ended.
   This program is all three of them: the test, the one that is killed, and the process between. *)

module Lifeline = Fennec_dev.Lifeline

let failed = ref false
let check name ok = Printf.printf "  %s %s\n%!" (if ok then "ok  " else "FAIL") name; if not ok then failed := true

(* says "saved" when it may end in order *)
let program dir = [ "/bin/sh"; "-c"; Printf.sprintf "trap 'echo saved > %s/said; exit 0' TERM; echo $$ > %s/pid.new; mv %s/pid.new %s/pid; while :; do sleep 0.02; done" dir dir dir dir ]

let within seconds holds =
  let until = Unix.gettimeofday () +. seconds in
  let rec go () = holds () || (Unix.gettimeofday () < until && (Unix.sleepf 0.01; go ())) in
  go ()

let () =
  match Array.to_list Sys.argv with
  | _ :: command :: mark :: argv when command = Lifeline.command -> exit (Lifeline.hold ~mark argv)
  | [ _; "caller"; dir ] ->
    ignore (Lifeline.start ~mark:(Filename.concat dir "mark") ~stdout:Unix.stdout ~stderr:Unix.stderr (program dir));
    while true do Unix.sleep 1 done
  | _ ->
    let ended_by kill =
      let dir = Filename.temp_dir "lifeline" "" in
      let file name = Filename.concat dir name in
      let self = Sys.executable_name in
      let caller = Unix.create_process self [| self; "caller"; dir |] Unix.stdin Unix.stdout Unix.stderr in
      let started = within 10. (fun () -> Sys.file_exists (file "pid")) in
      let program = In_channel.with_open_bin (file "pid") (fun ic -> int_of_string (Option.get (In_channel.input_line ic))) in
      let marked = Sys.file_exists (file "mark") in
      kill ~caller ~program;
      let gone = within 10. (fun () -> match Unix.kill program 0 with () -> false | exception Unix.Unix_error _ -> true) in
      let in_order = within 0.5 (fun () -> Sys.file_exists (file "said") && not (Sys.file_exists (file "mark"))) in
      let killed = Sys.file_exists (file "mark") in
      (try Unix.kill caller Sys.sigkill with Unix.Unix_error _ -> ());
      ignore (Unix.waitpid [] caller);
      Array.iter (fun name -> Sys.remove (file name)) (Sys.readdir dir);
      Unix.rmdir dir;
      (started && marked && gone, in_order, killed)
    in
    let ran, in_order, _ = ended_by (fun ~caller ~program:_ -> Unix.kill caller Sys.sigkill) in
    check "the caller is killed: the program ends in order, and no mark stays" (ran && in_order);
    let ran, in_order, killed = ended_by (fun ~caller:_ ~program -> Unix.kill program Sys.sigkill) in
    check "the program is killed: the mark stays" (ran && killed && not in_order);
    if !failed then exit 1
