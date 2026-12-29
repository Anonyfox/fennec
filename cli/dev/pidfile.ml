(* See pidfile.mli. *)

let parse (body : string) : int list =
  String.split_on_char '\n' body
  |> List.filter_map (fun line -> match int_of_string_opt (String.trim line) with Some p when p > 1 -> Some p | _ -> None)

let render (pids : int list) : string = String.concat "" (List.map (fun p -> string_of_int p ^ "\n") pids)

let%test "a pidfile has a number in each line, none of them 0 or 1, and what else is there is not read" =
  parse "10\n\n  20 \nnope\n30" = [ 10; 20; 30 ] && parse "0\n1\n2\n" = [ 2 ]
  && render [ 1; 2; 3 ] = "1\n2\n3\n" && render [] = "" && parse (render [ 7; 8; 9 ]) = [ 7; 8; 9 ]

let rel = Filename.concat "_build" ".fennec_dev.pids"
let path_for ~root = Filename.concat root rel

(* The folder it was written in, which a copy of the project has not: the server that a copied file names is that of the original. *)
let place path = match Unix.stat (Filename.dirname path) with s -> Printf.sprintf "in %d:%d\n" s.st_dev s.st_ino | exception Unix.Unix_error _ -> ""

let record path pids =
  (* write-then-rename so a crash mid-write can't leave the next run a torn file (rename is
     atomic on POSIX); in the order given: the supervisor is first, and hears first that it has to end *)
  try
    let tmp = path ^ ".tmp" in
    let oc = open_out tmp in
    output_string oc (place path ^ render pids);
    close_out oc;
    Sys.rename tmp path
  with _ -> ()

let read path =
  match In_channel.with_open_bin path In_channel.input_all with
  | body when String.starts_with ~prefix:(place path) body -> Some (parse body)
  | _ | (exception Sys_error _) -> None

let%test "a copy of a project does not take the server of the original for its own" =
  let folder () = Filename.temp_dir "fennec-pids" "" in
  let one = folder () and other = folder () in
  let at folder = Filename.concat folder "pids" in
  record (at one) [ 7; 8 ];
  Out_channel.with_open_bin (at other) (fun out -> output_string out (In_channel.with_open_bin (at one) In_channel.input_all));
  let found = (read (at one), read (at other)) in
  List.iter (fun folder -> Sys.remove (at folder); Sys.rmdir folder) [ one; other ];
  found = (Some [ 7; 8 ], None)

let contains hay needle =
  let lh = String.length hay and ln = String.length needle in
  ln = 0 || (let rec go i = i + ln <= lh && (String.sub hay i ln = needle || go (i + 1)) in go 0)

(* the command name of a live pid via [ps], or None if it doesn't exist / ps is unavailable *)
let proc_comm pid =
  match (try Some (Unix.open_process_in (Printf.sprintf "ps -p %d -o comm= 2>/dev/null" pid)) with _ -> None) with
  | None -> None
  | Some ic ->
    let line = try Some (String.trim (input_line ic)) with _ -> None in
    ignore (Unix.close_process_in ic);
    (match line with Some "" | None -> None | x -> x)

let starts_with s pfx = let lp = String.length pfx in String.length s >= lp && String.sub s 0 lp = pfx
let ends_with s sfx = let ls = String.length s and lf = String.length sfx in ls >= lf && String.sub s (ls - lf) lf = sfx

(* is a process command name one of OURS (supervisor / dune / server / esbuild worker)? PURE — the
   identity gate, tested in isolation. Matched PRECISELY (exact name, "fennec" prefix, ".bc"
   suffix), never by loose substring: a recycled pid recorded under [_build] could otherwise be any
   process whose name merely CONTAINS "dune"/".bc" (e.g. "dunelike", "x.bcfg"), and the verdict
   gates a SIGKILL. *)
let comm_is_ours (comm : string) : bool =
  let b = Filename.basename comm in
  b = "dune" || b = "ocamlrun" || starts_with b "fennec" || ends_with b ".bc" || contains b "esbuild"

let%test "ours are dune, OCaml and Fennec with the server of the app, and nothing that is only called alike" =
  List.for_all comm_is_ours [ "dune"; "ocamlrun"; "fennec"; "/abs/_build/default/x/server.bc" ]
  && not (List.exists comm_is_ours [ "dunelike"; "x.bcfg"; "sleep"; "preserve" ])

(* IS this pid still one of OUR processes? Pids recycle — and this file lives under [_build], so it
   can even outlive a reboot — so reaping by bare number could SIGKILL whatever unrelated process
   now holds the pid. Verifying the command name first ({!comm_is_ours}) makes that impossible. *)
let is_fennec_proc pid = match proc_comm pid with None -> false | Some name -> comm_is_ours name

(* A fennec-COMMAND process: the dev supervisor, or an internal worker that shares the command name
   (today only `fennec __esbuild-worker`). These are the ones we SIGTERM for a GRACEFUL takedown — the
   supervisor's own signal handler then stops its server (frees the port), its dune --watch (releases
   the build lock + leaves a CONSISTENT build dir, NOT a half-written one), the parent of its servers and mongo,
   and removes this pidfile. The esbuild worker isn't auto-restarted, so signalling it directly is
   safe; we must NOT signal dune/server directly, as a still-live supervisor would just respawn them. *)
let comm_is_fennec (comm : string) : bool = starts_with (Filename.basename comm) "fennec"

let%test "only Fennec itself is asked to end, for it takes the others down" =
  List.for_all comm_is_fennec [ "fennec"; "/abs/_build/default/cli/fennec.exe" ] && not (List.exists comm_is_fennec [ "dune"; "ocamlrun"; "/abs/server.bc" ])

let is_fennec_cli pid = match proc_comm pid with None -> false | Some name -> comm_is_fennec name

let running ~root =
  match read (path_for ~root) with Some (first :: _) when is_fennec_cli first -> Some first | _ -> None

let reap_stale ~cwd =
  match Build_dir.workspace_root cwd with
  | None -> ()
  | Some root -> (
    let path = path_for ~root in
    match read path with
    | None -> ()
    | Some recorded ->
      (* 1. GRACEFUL: ask the previous supervisor to shut itself (and its tree) down cleanly. *)
      let supervisors = List.filter is_fennec_cli recorded in
      List.iter (fun p -> try Unix.kill p Sys.sigterm with _ -> ()) supervisors;
      (* 2. wait for that clean exit — the handler removes this pidfile once it is DONE (server stopped,
         dune --watch fully shut down so the lock is free + the build dir consistent). After a kill -9 nobody
         removes it: then until the process that holds its dune has ended, which it does once dune has saved
         ({!Lifeline}). By name, not by [kill 0]: a zombie waits for its parent, which we are not. *)
      let rec wait since =
        if Sys.file_exists path && Unix.gettimeofday () -. since < Lifeline.patience +. 1. && List.exists is_fennec_cli supervisors
        then (Command.sleep 0.05; wait since)
      in
      wait (Unix.gettimeofday ());
      (* 3. BACKSTOP: SIGKILL anything of OURS still alive — a hung supervisor, or orphans a previous
         `kill -9` left with no supervisor to reap them. The identity gate keeps a recycled pid (now an
         unrelated process) safe. *)
      List.iter (fun pid -> if is_fennec_proc pid then (try Unix.kill pid Sys.sigkill with _ -> ())) recorded;
      try Sys.remove path with _ -> ())
