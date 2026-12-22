(* The child reaper: kill_all ends every tracked child, asking first, forcing the ones that will not go; an untracked
   one survives. Real processes, each waited for by what it prints or by waitpid, so there are no timing sleeps. *)

module R = Fennec_testcmd.Reaper

let fails = ref 0
let check name c = if c then Printf.printf "  ok   %s\n" name else (incr fails; Printf.printf "  FAIL %s\n" name)

let spawn_sleep () = Unix.create_process "/bin/sleep" [| "/bin/sleep"; "30" |] Unix.stdin Unix.stdout Unix.stderr
let alive pid = match Unix.waitpid [ Unix.WNOHANG ] pid with 0, _ -> true | _ -> false | exception Unix.Unix_error _ -> false

(* a shell that has set its trap: it says so before this returns *)
let spawn_trapping trap =
  let r, w = Unix.pipe ~cloexec:true () in
  let script = Printf.sprintf "trap %s TERM; echo up; while :; do sleep 0.01; done" (Filename.quote trap) in
  let pid = Unix.create_process "/bin/sh" [| "sh"; "-c"; script |] Unix.stdin w Unix.stderr in
  Unix.close w;
  ignore (Unix.read r (Bytes.create 1) 0 1);
  (pid, r)

let () =
  let p1 = spawn_sleep () and p2 = spawn_sleep () in
  R.track p1; R.track p2;
  R.kill_all ();
  check "kill_all ends tracked p1" (not (alive p1));
  check "kill_all ends tracked p2" (not (alive p2));
  R.untrack p1; R.untrack p2;

  (* a suite gets to take down what it started itself *)
  let mark = Filename.temp_file "reaper" "" in
  let tidy, out = spawn_trapping (Printf.sprintf "echo tidy > %s; exit 0" (Filename.quote mark)) in
  R.track tidy;
  R.kill_all ();
  check "a child is asked to stop, and may clean up" (String.trim (In_channel.with_open_bin mark In_channel.input_all) = "tidy");
  R.untrack tidy; Unix.close out; Sys.remove mark;

  let stubborn, out = spawn_trapping "" in
  R.track stubborn;
  R.kill_all ();
  check "one that will not go is killed" (match Unix.waitpid [] stubborn with _, Unix.WSIGNALED s -> s = Sys.sigkill | _ -> false);
  R.untrack stubborn; Unix.close out;

  (* an untracked child is left alone *)
  let p3 = spawn_sleep () in
  R.track p3; R.untrack p3;
  R.kill_all ();
  check "untracked pid survives kill_all" (alive p3);
  Unix.kill p3 Sys.sigkill; ignore (Unix.waitpid [] p3);

  check "kill_all on empty registry is safe" (try R.kill_all (); true with _ -> false);

  if !fails = 0 then print_endline "all Reaper tests passed." else (Printf.printf "%d FAILED\n" !fails; exit 1)
