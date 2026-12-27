(* See port.mli. Who is listening on a TCP port, and whether a holder is our own dev server.

   The reclaim path SIGKILLs, so [is_ours] — the decision that gates the kill — is a pure, anchored
   predicate, unit-tested in isolation: it recognises our server binary as the PROGRAM being run
   (argv[0]), never a process that merely mentions the path as an argument (an editor, a grep). It
   errs toward NOT-ours; the cost of a miss is a leftover we name instead of auto-kill, vs. the cost
   of a false positive being SIGKILLing the wrong process. *)

(* the path from "_build/" onward (e.g. "_build/default/examples/site/server.bc"); the whole string
   if there is no "_build/". This build-relative tail is what we match, so a leftover started either
   absolutely (by a prior supervisor) or relatively is recognised by the same rule. *)
let build_tail exe =
  let needle = "_build/" in
  let ln = String.length exe and lk = String.length needle in
  let rec find i = if i + lk > ln then None else if String.sub exe i lk = needle then Some i else find (i + 1) in
  match find 0 with Some i -> String.sub exe i (ln - i) | None -> exe

let basename p = match String.rindex_opt p '/' with Some i -> String.sub p (i + 1) (String.length p - i - 1) | None -> p
let starts_with s pfx = let lp = String.length pfx in String.length s >= lp && String.sub s 0 lp = pfx

(* does token [t] denote our build artifact? its "_build/…" tail matches at a path boundary (start
   or '/'), so "…/myfake_build/…/server.bc" and a longer "…/notserver.bc" don't slip through *)
let is_artifact ~tail t =
  let lt = String.length tail and la = String.length t in
  lt > 0 && la >= lt && String.sub t (la - lt) lt = tail && (la = lt || t.[la - lt - 1] = '/')

(* `_build/<profile>/default/X` (the dev loop's ISOLATED build dir — see {!Build_dir}) -> `_build/
   default/X` (the form a plain `dune build` uses). The dev loop runs the server out of
   `_build/fastdev.noindex/default/…`, but a leftover may be the de-isolated `_build/default/…` (a plain build,
   or the test harness's default-built exe) — both are the SAME logical server, so reclaim must
   recognise either. Unchanged for a tail that is already on the default dir. *)
let deprofile tail =
  let p = "_build/" in
  if not (starts_with tail p) then tail
  else
    let rest = String.sub tail (String.length p) (String.length tail - String.length p) in
    match String.index_opt rest '/' with
    | Some i when String.sub rest 0 i <> "default" ->
      let after = String.sub rest (i + 1) (String.length rest - i - 1) in
      if starts_with after "default/" then p ^ after else tail
    | _ -> tail

let is_ours ~exe ~cmd =
  let want = deprofile (build_tail exe) in
  (* BOTH sides are de-isolated before matching, so a leftover from ANY build dir of the same logical
     server is ours — the default dir, the isolated one, or one an older fennec named differently
     (`_build/fastdev` before `_build/fastdev.noindex`). Only the `_build/…` tail is rewritten;
     [is_artifact]'s path-boundary check still runs on the token, so a fake `…/myfake_build/…` can't
     slip through. *)
  let our t =
    let tail = build_tail t in
    let token = String.sub t 0 (String.length t - String.length tail) ^ deprofile tail in
    is_artifact ~tail:want token
  in
  match String.split_on_char ' ' (String.trim cmd) |> List.filter (fun s -> s <> "") with
  | [] -> false
  | argv0 :: rest ->
    (* our server is the PROGRAM being run: either argv[0] directly (a native exe, or a .bc with a
       custom runtime), or — the common bytecode case where ps shows "/…/ocamlrun _build/…/server.bc"
       — an argument of the OCaml runtime. Requiring an ocamlrun argv[0] for the argument case is
       what separates us from "vim _build/…/server.bc" / "sh -c …", where the path is merely an arg. *)
    our argv0 || (starts_with (basename argv0) "ocamlrun" && List.exists our rest)

let%test "exe without _build matches its full path as argv0" =
  is_ours ~exe:"/opt/app/server.bc" ~cmd:"/opt/app/server.bc"

let%fixture exe_ = "_build/default/examples/site/server.bc"

let%test "ocamlrun running our .bc is ours (abs runtime)" =
  is_ours ~exe:exe_ ~cmd:"/Users/x/.opam/5.4.1/bin/ocamlrun _build/default/examples/site/server.bc"

let%test "ocamlrun running our .bc is ours (bare runtime)" =
  is_ours ~exe:exe_ ~cmd:("ocamlrun " ^ exe_)

let%test "our relative path as argv0 is ours" =
  is_ours ~exe:exe_ ~cmd:exe_

let%test "our absolute path as argv0 is ours" =
  is_ours ~exe:exe_ ~cmd:"/Users/x/proj/_build/default/examples/site/server.bc"

let%test "our server with args after argv0 is ours" =
  is_ours ~exe:exe_ ~cmd:(exe_ ^ " --some-flag")

let%test "abs exe param matches a relatively-started holder" =
  is_ours ~exe:"/abs/proj/_build/default/examples/site/server.bc" ~cmd:exe_

let%test "vim editing the path is NOT ours (path is argv[1])" =
  not (is_ours ~exe:exe_ ~cmd:("vim " ^ exe_))

let%test "a different app's server is NOT ours" =
  not (is_ours ~exe:exe_ ~cmd:"_build/default/examples/admin/server.bc")

let%test "a foreign listener (python) is NOT ours" =
  not (is_ours ~exe:exe_ ~cmd:"python3 -m http.server 8200 --bind 127.0.0.1")

let%test "a non-'/'-boundary near-miss path is NOT ours" =
  not (is_ours ~exe:exe_ ~cmd:"/foo/myfake_build/default/examples/site/server.bc")

let%test "the bare path as argv[1] of a wrapper is NOT ours" =
  not (is_ours ~exe:exe_ ~cmd:("/bin/sh -c " ^ exe_))

let%test "empty command is NOT ours" =
  not (is_ours ~exe:exe_ ~cmd:"")

(* cross-build-dir: the dev loop runs the server from _build/fastdev.noindex/default/…, but a leftover
   (or the test harness's exe) may be the plain _build/default/… form — both are the same logical server *)
let%fixture fastdev_ = "/p/_build/fastdev.noindex/default/examples/site/server.bc"

let%test "a fastdev leftover is ours to a fastdev dev (the real-operation case)" =
  is_ours ~exe:fastdev_ ~cmd:("/x/ocamlrun " ^ fastdev_)

let%test "a DEFAULT leftover is ours to a FASTDEV dev (de-isolated form)" =
  is_ours ~exe:fastdev_ ~cmd:"/x/ocamlrun /p/_build/default/examples/site/server.bc"

let%test "a leftover from an older fennec's build dir (_build/fastdev) is ours" =
  is_ours ~exe:fastdev_ ~cmd:"/x/ocamlrun /p/_build/fastdev/default/examples/site/server.bc"
  && is_ours ~exe:"/p/_build/fastdev/default/examples/site/server.bc" ~cmd:("/x/ocamlrun " ^ fastdev_)

let%test "a fastdev near-miss (myfake_build) is still NOT ours" =
  not (is_ours ~exe:fastdev_ ~cmd:"/foo/myfake_build/fastdev/default/examples/site/server.bc")

let%test "a different app is NOT ours even across build dirs" =
  not (is_ours ~exe:fastdev_ ~cmd:"/x/ocamlrun /p/_build/default/examples/admin/server.bc")

(* Linux without lsof (e.g. CI runner images): the same answer from /proc. [listening_inodes ~port
   text] is pure over one /proc/net/tcp{,6} table — the socket inodes in state 0A (LISTEN) whose local
   address ends in [:PORT] (uppercase hex); then every /proc/<pid>/fd that links to [socket:[inode]]
   is a holder, and /proc/<pid>/cmdline (NUL-separated argv) is its command. Processes we may not
   inspect are skipped, exactly as lsof skips them for an unprivileged user. *)
let listening_inodes ~port text =
  let suffix = Printf.sprintf ":%04X" port in
  String.split_on_char '\n' text
  |> List.filter_map (fun line ->
         match String.split_on_char ' ' line |> List.filter (fun f -> f <> "") with
         | _sl :: local :: _remote :: "0A" :: _ :: _ :: _ :: _ :: _ :: inode :: _
           when String.ends_with ~suffix local && inode <> "0" -> Some inode
         | _ -> None)

let%test "listening_inodes: LISTEN sockets on the port only (v4 + v6 rows)" =
  let table =
    String.concat "\n"
      [ "  sl  local_address rem_address   st tx_queue rx_queue tr tm->when retrnsmt   uid  timeout inode";
        "   0: 0100007F:0FA0 00000000:0000 0A 00000000:00000000 00:00000000 00000000  1001        0 4242 1 0000000000000000 100 0 0 10 0";
        "   1: 0100007F:0FA0 0100007F:C350 01 00000000:00000000 00:00000000 00000000  1001        0 4343 1 0000000000000000 20 4 30 10 -1";
        "   2: 0100007F:0FA1 00000000:0000 0A 00000000:00000000 00:00000000 00000000  1001        0 4444 1 0000000000000000 100 0 0 10 0";
        "   3: 00000000000000000000000001000000:0FA0 00000000000000000000000000000000:0000 0A 00000000:00000000 00:00000000 00000000  1001        0 4545 1 0000000000000000 100 0 0 10 0" ]
  in
  listening_inodes ~port:4000 table = [ "4242"; "4545" ]

let read_file path = try Some (In_channel.with_open_bin path In_channel.input_all) with _ -> None

let proc_listeners port =
  let inodes =
    List.concat_map
      (fun t -> match read_file t with Some text -> listening_inodes ~port text | None -> [])
      [ "/proc/net/tcp"; "/proc/net/tcp6" ]
  in
  if inodes = [] then []
  else
    let wanted = List.map (fun i -> "socket:[" ^ i ^ "]") inodes in
    let pids = try Sys.readdir "/proc" |> Array.to_list |> List.filter_map int_of_string_opt with _ -> [] in
    List.filter_map
      (fun pid ->
        let fd_dir = Printf.sprintf "/proc/%d/fd" pid in
        let holds =
          try Sys.readdir fd_dir |> Array.exists (fun fd -> try List.mem (Unix.readlink (Filename.concat fd_dir fd)) wanted with _ -> false)
          with _ -> false
        in
        if not holds || pid <= 1 then None
        else
          let cmd =
            match read_file (Printf.sprintf "/proc/%d/cmdline" pid) with
            | Some raw -> String.trim (String.map (fun c -> if c = '\000' then ' ' else c) raw)
            | None -> ""
          in
          Some (pid, cmd))
      pids

let lsof_listeners port =
  match (try Some (Unix.open_process_in (Printf.sprintf "lsof -nP -iTCP:%d -sTCP:LISTEN -t 2>/dev/null" port)) with _ -> None) with
  | None -> []
  | Some ic ->
    let pids = ref [] in
    (try
       while true do
         (* never ourselves *)
         match int_of_string_opt (String.trim (input_line ic)) with Some p when p > 1 && p <> Unix.getpid () -> pids := p :: !pids | _ -> ()
       done
     with End_of_file -> ());
    ignore (Unix.close_process_in ic);
    List.map
      (fun p ->
        let cmd =
          match (try Some (input_line (Unix.open_process_in (Printf.sprintf "ps -p %d -o args= 2>/dev/null" p))) with _ -> None) with
          | Some s -> String.trim s
          | None -> ""
        in
        (p, cmd))
      !pids

(* lsof where it answers (macOS, most Linux desktops); /proc when lsof is absent or finds nothing *)
let listeners port =
  match lsof_listeners port with
  | [] when Sys.file_exists "/proc/net/tcp" -> proc_listeners port
  | l -> l

let reclaim ~exe port =
  let mine = List.filter (fun (_, cmd) -> is_ours ~exe ~cmd) (listeners port) in
  List.iter (fun (pid, _) -> try Unix.kill pid Sys.sigkill with _ -> ()) mine;
  if mine <> [] then Unix.sleepf 0.2 (* let the port actually free before the retry binds *);
  mine <> []

let foreign_holder ~exe port = List.find_opt (fun (_, cmd) -> not (is_ours ~exe ~cmd)) (listeners port)

(* A server does not open its ports itself while it is developed: the parent that all servers are copies of has them, so a visitor who comes between two servers waits
   for the next one. Here they are only looked at, for whoever has one already has to be named before anything is started. *)
let is_answered port =
  let at host =
    let socket = Unix.socket ~cloexec:true (Unix.domain_of_sockaddr (ADDR_INET (host, port))) SOCK_STREAM 0 in
    Fun.protect ~finally:(fun () -> Unix.close socket) (fun () -> match Unix.connect socket (ADDR_INET (host, port)) with () -> true | exception Unix.Unix_error _ -> false)
  in
  List.exists (fun host -> try at host with Unix.Unix_error _ -> false) [ Unix.inet_addr_loopback; Unix.inet6_addr_loopback ]

(* A server that was left behind lets others listen beside it, so it has to be asked for *)
let take where ~have ports =
  let one (sockets, held) port = if (not (List.mem port have)) && is_answered port then (sockets, port :: held) else match Paw.Listener.open_ ~beside:true where ~port with Ok more -> (sockets @ more, held) | Error _ -> (sockets, port :: held) in
  let sockets, held = List.fold_left one ([], []) (List.sort_uniq compare ports) in
  (sockets, List.rev held)

let%test_unit "a port that is free, and one that somebody has" =
  let where = Result.get_ok (Paw.Listener.of_env ~dev:true) in
  let theirs = Unix.socket ~cloexec:true PF_INET SOCK_STREAM 0 in
  Unix.bind theirs (ADDR_INET (Unix.inet_addr_loopback, 0));
  Unix.listen theirs 1;
  let port = match Unix.getsockname theirs with ADDR_INET (_, port) -> port | ADDR_UNIX _ -> 0 in
  Hunt_unit.check "it is not taken away" (take where ~have:[] [ port ] = ([], [ port ]));
  Unix.close theirs;
  let sockets, held = take where ~have:[] [ port ] in
  List.iter Unix.close sockets;
  Hunt_unit.check "and free it can be had" (held = [] && List.length sockets = 1)

let port_of_url url =
  (* "http://localhost:9134" / "https://localhost:9134/x" -> 9134 *)
  match String.rindex_opt url ':' with
  | None -> None
  | Some i ->
    let rest = String.sub url (i + 1) (String.length url - i - 1) in
    let digits = match String.index_opt rest '/' with Some j -> String.sub rest 0 j | None -> rest in
    int_of_string_opt digits

let%test "a dev url's port is read back; a url without one is None" =
  port_of_url "http://localhost:9134" = Some 9134
  && port_of_url "https://localhost:9135/admin" = Some 9135
  && port_of_url "http://localhost" = None
