(* How a server ends: a job that runs has the time that is left, one that is broken off is done by the next server, and what always runs is
   over. The server is this program, started again. *)

module Work = Fennec_pulse_workflow

let say what = Printf.printf "%s\n%!" what

let () =
  match Option.map float_of_string (Sys.getenv_opt "JOB_TAKES") with
  | None -> ()
  | Some seconds ->
    Work.Schedule.every 86_400. ~name:"nightly" (fun () -> say "job begins"; Eio.Time.sleep (Fennec.clock ()) seconds; say "job is done");
    Work.Always.register ~name:"follow" (fun () -> say "follows"; Fun.protect ~finally:(fun () -> say "follows no more") Eio.Fiber.await_cancel);
    Fennec.serve ~grace:1.5 [ Fennec.endpoint "web" [] ];
    say "ended";
    exit 0

let free_port () =
  let door = Unix.(socket PF_INET SOCK_STREAM 0) in
  Fun.protect ~finally:(fun () -> Unix.close door) @@ fun () ->
  Unix.(bind door (ADDR_INET (inet_addr_loopback, 0)));
  match Unix.getsockname door with ADDR_INET (_, port) -> port | _ -> assert false

let failed = ref false

let () =
  let dir = Unix.realpath (Filename.temp_dir "fennec-ending" "") in
  let files = Filename.concat dir "main" in
  (* runs until it has said [until], is told to end then, and gives what it said and how long the end took *)
  let server ~job_takes ~until =
    let ours =
      [ ("JOB_TAKES", string_of_float job_takes); ("MONGO_URL", "burrow://" ^ files); ("FENNEC_ENV", "production"); ("FENNEC_SECRET", String.make 40 's');
        ("FENNEC_PORT", string_of_int (free_port ())); ("FENNEC_HOST", "127.0.0.1") ]
    in
    let is_ours set = List.exists (fun (name, _) -> String.starts_with ~prefix:(name ^ "=") set) ours in
    let others = List.filter (fun set -> not (is_ours set)) (Array.to_list (Unix.environment ())) in
    let env = Array.of_list (List.map (fun (name, value) -> name ^ "=" ^ value) ours @ others) in
    let out, their_out = Unix.pipe ~cloexec:true () in
    let pid = Unix.create_process_env Sys.executable_name [| Sys.executable_name |] env Unix.stdin their_out Unix.stderr in
    Unix.close their_out;
    let out = Unix.in_channel_of_descr out in
    let rec listen said = match input_line out with line when line = until -> line :: said | line -> listen (line :: said) | exception End_of_file -> said in
    let before = listen [] in
    let told = Unix.gettimeofday () in
    Unix.kill pid Sys.sigterm;
    let rec rest said = match input_line out with line -> rest (line :: said) | exception End_of_file -> said in
    let said = List.rev (rest before) in
    close_in out;
    let _, status = Unix.waitpid [] pid in
    (said, status = Unix.WEXITED 0, Unix.gettimeofday () -. told)
  in
  let check name ((said, is_well, took) as ended) expected =
    let ok = is_well && expected ended in
    Printf.printf "  %s %s\n%!" (if ok then "ok  " else "FAIL") name;
    if not ok then begin failed := true; Printf.printf "    in %.1f s, %s: %s\n%!" took (if is_well then "well" else "badly") (String.concat ", " said) end
  in
  check "one that takes longer than there is time is broken off" (server ~job_takes:60. ~until:"job begins") (fun (said, _, took) ->
      (not (List.mem "job is done" said)) && List.mem "follows no more" said && took < 6.);
  check "the next server does it, and has the time to finish" (server ~job_takes:0.7 ~until:"job begins") (fun (said, _, _) ->
      List.mem "job is done" said && List.mem "ended" said);
  check "then its turn is over, and what always runs has begun at once" (server ~job_takes:0. ~until:"follows") (fun (said, _, _) ->
      (not (List.mem "job begins" said)) && List.mem "follows no more" said);
  Array.iter (fun name -> Sys.remove (Filename.concat files name)) (Sys.readdir files);
  Sys.rmdir files;
  Sys.rmdir dir;
  if !failed then exit 1
