(* See port.mli. *)

let rec find ?(from = 0) part text =
  if from + String.length part > String.length text then None else if String.sub text from (String.length part) = part then Some from else find ~from:(from + 1) part text

let after n text = String.sub text n (String.length text - n)

(* What a process runs: the program itself, or what ocamlrun was started with. Whoever only names the path, as an editor or a shell does, runs something else. A path may
   have blanks in it, so this is the rest of the line, with the arguments. *)
let run_by command =
  let rec past_options text =
    let text = String.trim text in
    if not (String.starts_with ~prefix:"-" text) then text else match String.index_opt text ' ' with Some i -> past_options (after i text) | None -> ""
  in
  let runtime = "ocamlrun " in
  match find runtime command with
  | Some 0 -> past_options (after (String.length runtime) command)
  | Some i when command.[0] = '/' && command.[i - 1] = '/' && not (match find " -" command with Some option -> option < i | None -> false) -> past_options (after (i + String.length runtime) command)
  | _ -> command

(* the project that it was built in, and its place in the build folder there *)
let built_in ~cwd program =
  let folder = "_build/" in
  if String.starts_with ~prefix:folder program then Option.map (fun root -> (root, after (String.length folder) program)) (cwd ())
  else if not (String.starts_with ~prefix:"/" program) then None
  else Option.map (fun i -> (String.sub program 0 i, after (i + 1 + String.length folder) program)) (find ("/" ^ folder) program)

type owner = Ours | Another_project | Foreign

let is_at text inside = String.starts_with ~prefix:text inside && (String.length inside = String.length text || inside.[String.length text] = ' ')

(* [loop.noindex/programs/<what it is made of>/fennec_parent.bc] *)
let is_parent inside =
  match String.split_on_char '/' inside with
  | loop :: "programs" :: _ :: program :: _ -> String.starts_with ~prefix:"loop" loop && is_at "fennec_parent.bc" program
  | _ -> false

(* The dev loop's server, a plain build's and a test's are the same one in different build folders. *)
let is_server ~own inside = is_at own inside || match String.index_opt inside '/' with Some i -> is_at own (after (i + 1) inside) | None -> false

let is_same_folder a b = a = b || match Unix.(realpath a, realpath b) with a, b -> a = b | exception Unix.Unix_error _ -> false

let owner ~exe ?(cwd = fun () -> None) command =
  match (built_in ~cwd:(fun () -> Some (Sys.getcwd ())) exe, built_in ~cwd (run_by command)) with
  | Some (root, own), Some (folder, inside) when (is_parent inside || is_server ~own inside) && is_same_folder root folder -> Ours
  | _, Some (_, inside) when is_parent inside -> Another_project
  | None, None when is_at exe command -> Ours
  | _ -> Foreign

let%fixture owner_of ?(exe = "/p/_build/default/examples/site/server.bc") ?cwd command = owner ~exe ?cwd:(Option.map (fun folder () -> Some folder) cwd) command

let%test "a server and a parent of this project, whichever build they are of" =
  List.for_all (fun command -> owner_of command = Ours)
    [ "/x/ocamlrun /p/_build/default/examples/site/server.bc"; "/p/_build/default/examples/site/server.bc --some"; "/x/ocamlrun -b /p/_build/fastdev.noindex/default/examples/site/server.bc";
      "/x/ocamlrun /p/_build/loop.noindex/programs/c57b/fennec_parent.bc"; "/x y/bin/ocamlrun /p/_build/loop-debug.noindex/programs/1/fennec_parent.bc" ]
  && owner_of ~cwd:"/p" "ocamlrun _build/default/examples/site/server.bc" = Ours
  && owner_of ~exe:"/a b/_build/default/server.bc" "/x/ocamlrun /a b/_build/default/server.bc" = Ours

let%test "the same place in another project is not this one" =
  owner_of ~exe:"/p/_build/default/server.bc" "/x/ocamlrun /q/_build/default/server.bc" = Foreign
  && owner_of ~cwd:"/q" "ocamlrun _build/default/examples/site/server.bc" = Foreign
  && owner_of "ocamlrun _build/default/examples/site/server.bc" = Foreign
  && owner_of "/x/ocamlrun /q/_build/loop.noindex/programs/c57b/fennec_parent.bc" = Another_project

let%test "neither is another app, nor who only names it" =
  List.for_all (fun command -> owner_of ~cwd:"/p" command = Foreign)
    [ "/x/ocamlrun /p/_build/default/examples/admin/server.bc"; "/x/ocamlrun /p/my_build/default/examples/site/server.bc"; "vim /p/_build/default/examples/site/server.bc";
      "/bin/sh -c /x/ocamlrun /p/_build/default/examples/site/server.bc"; "python3 -m http.server 8200 --bind 127.0.0.1"; "" ]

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

(* where a process was started, for a path that counts from there *)
let folder_of pid () =
  match Unix.readlink (Printf.sprintf "/proc/%d/cwd" pid) with
  | folder -> Some folder
  | exception Unix.Unix_error _ -> (
    let named line = if String.starts_with ~prefix:"n" line then Some (String.sub line 1 (String.length line - 1)) else None in
    match Command.run [ "lsof"; "-a"; "-p"; string_of_int pid; "-d"; "cwd"; "-Fn" ] with ended -> List.find_map named (String.split_on_char '\n' ended.out))

let owned ~exe port = List.map (fun (pid, command) -> (owner ~exe ~cwd:(folder_of pid) command, (pid, command))) (listeners port)

let reclaim ~exe port =
  let mine = List.filter (fun (owner, _) -> owner = Ours) (owned ~exe port) in
  List.iter (fun (_, (pid, _)) -> try Unix.kill pid Sys.sigkill with _ -> ()) mine;
  if mine <> [] then Unix.sleepf 0.2 (* let the port actually free before the retry binds *);
  mine <> []

let foreign_holder ~exe port = Option.map snd (List.find_opt (fun (owner, _) -> owner <> Ours) (owned ~exe port))
let is_another_projects ~exe port = List.mem_assoc Another_project (owned ~exe port)

(* A server does not open its ports itself while it is developed: the parent that all servers are copies of has them, so a visitor who comes between two servers waits
   for the next one. Here they are only looked at, for whoever has one already has to be named before anything is started. *)
let is_answered port =
  let at host =
    let socket = Unix.socket ~cloexec:true (Unix.domain_of_sockaddr (ADDR_INET (host, port))) SOCK_STREAM 0 in
    Fun.protect ~finally:(fun () -> Unix.close socket) (fun () -> match Unix.connect socket (ADDR_INET (host, port)) with () -> true | exception Unix.Unix_error _ -> false)
  in
  List.exists (fun host -> try at host with Unix.Unix_error _ -> false) [ Unix.inet_addr_loopback; Unix.inet6_addr_loopback ]

(* A server that was left behind lets others listen beside it, so it has to be asked for *)
let take where ports =
  let one (sockets, held) port = if is_answered port then (sockets, port :: held) else match Paw.Listener.open_ ~beside:true where ~port with Ok more -> (sockets @ more, held) | Error _ -> (sockets, port :: held) in
  let sockets, held = List.fold_left one ([], []) (List.sort_uniq compare ports) in
  (sockets, List.rev held)

let%test_unit "a port that is free, and one that somebody has" =
  let where = Result.get_ok (Paw.Listener.of_env ~dev:true) in
  let theirs = Unix.socket ~cloexec:true PF_INET SOCK_STREAM 0 in
  Unix.bind theirs (ADDR_INET (Unix.inet_addr_loopback, 0));
  Unix.listen theirs 1;
  let port = match Unix.getsockname theirs with ADDR_INET (_, port) -> port | ADDR_UNIX _ -> 0 in
  Hunt_unit.check "it is not taken away" (take where [ port ] = ([], [ port ]));
  Unix.close theirs;
  let sockets, held = take where [ port ] in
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
