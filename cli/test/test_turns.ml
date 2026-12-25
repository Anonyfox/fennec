(* Several fennecs in one folder and at one moment: each has its turn at dune, and ports of its own. *)

let () = ignore (Unix.alarm 60)  (* a test that waits for ever is wrong, and shall say so *)

let fail what = prerr_endline ("FAIL " ^ what); exit 1

(* [run] in another process, which holds what it has got until [release] *)
let beside run =
  let ready, is_ready = Unix.pipe () and stay, release = Unix.pipe () in
  match Unix.fork () with
  | 0 ->
    run (fun () -> ignore (Unix.write_substring is_ready "." 0 1); ignore (Unix.read stay (Bytes.create 1) 0 1));
    Unix._exit 0
  | pid -> ignore (Unix.read ready (Bytes.create 1) 0 1); (pid, release)

(* not by closing it: whoever is forked meanwhile has it too *)
let let_go release = ignore (Unix.write_substring release "." 0 1)

let () =
  let root = Filename.temp_dir "fennec-turns" "" in
  let build = Filename.concat root "_build" and log = Filename.concat root "log" in
  Unix.mkdir build 0o755;
  let note word = Out_channel.with_open_gen [ Open_append; Open_creat ] 0o600 log (fun out -> output_string out word) in
  let in_turn word stay = Fennec_dev.Build_dir.in_turn ~context:(Filename.concat build "default") ~worked:(fun () -> true) (fun () -> note (word ^ " begins, "); stay (); note (word ^ " ends, ")) in
  let first, release = beside (in_turn "one") in
  (match Unix.fork () with
  | 0 -> in_turn "two" ignore; Unix._exit 0
  | waits ->
    Unix.sleepf 0.2;
    let_go release;
    ignore (Unix.waitpid [] first);
    ignore (Unix.waitpid [] waits));
  let said = In_channel.with_open_bin log In_channel.input_all in
  if said <> "one begins, one ends, two begins, two ends, " then fail ("they do not take turns: " ^ said);
  print_endline "  ok   each has its turn at dune"

let () =
  let free = Fennec_testcmd.Claim.block ~exe:"/nowhere/server.bc" in
  let port = 58200 in
  let other, release = beside (fun stay -> if free port then stay ()) in
  if free port then fail "two have the same ports";
  let_go release;
  ignore (Unix.waitpid [] other);
  if not (free port) then fail "the ports of a run that has ended stay taken";
  print_endline "  ok   each has ports of its own, for as long as it runs"
