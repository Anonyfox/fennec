(* The dev ports, held by the supervisor across server restarts.

   A restart used to close the server's listening sockets with the process, so for the moment between
   the old server's exit and the new one's bind, every connection — the reload the browser fires, the
   livereload socket reconnecting, an agent's probe — was refused and had to retry on a timer. The
   supervisor now binds each dev port ONCE and hands the very same socket to every server it spawns
   ([FENNEC_LISTEN_FDS], see {!Fennec_host.Dev_proto}): a connection made during a restart waits in the
   kernel's backlog and is accepted by the new server the moment it is up.

   The sockets stay close-on-exec, so no other child (dune, the workers) inherits a port; they are
   made inheritable only for the one spawn of the server ({!inheritable}).

   The first server binds its ports itself (they are known only once it reports them). To take them
   over without a gap, the supervisor binds with SO_REUSEPORT while that server still listens — it
   opted in after its own bind (Paw's dev mode) — and on BSD/macOS the last-bound listener takes every
   new connection, so they queue for the next server while the first one stops. A plain bind is still
   refused against either socket, so a second server never slips onto a port. Where a platform will
   not let the hold join, it simply binds after the stop instead. Linux gives a new connection to
   either of the two, and macOS with FENNEC_HOST for every address to the first-bound one: there the
   end of the first server, and only of that one, can reset one that comes just then. *)

type t = { where : Paw.Listener.t; mutable held : (int * Unix.file_descr) list (* a port once for each address *) }

let create where = { where; held = [] }

(* a Unix fd IS its int; the stdlib only hides the type *)
let int_of_fd (fd : Unix.file_descr) : int = Obj.magic fd

(* none where something else holds it: the server binds it itself and reports a conflict the usual way *)
let bind_port t port = match Paw.Listener.open_ ~beside:true t.where ~port with Ok sockets -> List.map (fun fd -> (port, fd)) sockets | Error _ -> []

let hold t ports =
  let ports = List.sort_uniq compare ports in
  let keep, release = List.partition (fun (p, _) -> List.mem p ports) t.held in
  List.iter (fun (_, fd) -> try Unix.close fd with Unix.Unix_error _ -> ()) release;
  t.held <- keep @ List.concat_map (fun p -> if List.mem_assoc p keep then [] else bind_port t p) ports

let ports t = List.sort_uniq compare (List.map fst t.held)
let env_value t = Fennec_host.Dev_proto.encode_listen_fds (List.map (fun (p, fd) -> (p, int_of_fd fd)) t.held)

let inheritable t f =
  List.iter (fun (_, fd) -> Unix.clear_close_on_exec fd) t.held;
  Fun.protect ~finally:(fun () -> List.iter (fun (_, fd) -> try Unix.set_close_on_exec fd with Unix.Unix_error _ -> ()) t.held) f

let release_all t =
  List.iter (fun (_, fd) -> try Unix.close fd with Unix.Unix_error _ -> ()) t.held;
  t.held <- []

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

let%fixture for_this_machine_ () = create (Result.get_ok (Paw.Listener.of_env ~dev:true))

let%test "hold binds each port once, keeps it across calls, and releases a port no longer wanted" =
  let t = for_this_machine_ () in
  (* two free ports, found by binding 0 and releasing *)
  let free () =
    let s = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
    Unix.bind s (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
    let p = match Unix.getsockname s with Unix.ADDR_INET (_, p) -> p | _ -> 0 in
    Unix.close s;
    p
  in
  let a = free () and b = free () in
  hold t [ a; b ];
  let first = List.assoc a t.held in
  hold t [ a ];
  let kept = List.assoc_opt a t.held = Some first && not (List.mem_assoc b t.held) in
  (* the released port is free again *)
  let reusable = match bind_port t b with [ (_, fd) ] -> Unix.close fd; true | _ -> false in
  let encoded = Fennec_host.Dev_proto.parse_listen_fds (env_value t) = [ (a, int_of_fd first) ] in
  release_all t;
  kept && reusable && encoded && ports t = []

let%test "the first server's own port is taken over before it stops: new connections queue on the held socket; a plain bind still conflicts" =
  (* the first server, as Paw's dev mode binds it: plain bind + listen, SO_REUSEPORT opted in after *)
  let server = Unix.socket ~cloexec:true Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.setsockopt server Unix.SO_REUSEADDR true;
  Unix.bind server (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
  Unix.listen server 16;
  let port = match Unix.getsockname server with Unix.ADDR_INET (_, p) -> p | _ -> 0 in
  Unix.setsockopt server Unix.SO_REUSEPORT true;
  (* another server (or a stale one) binding plainly is refused, exactly as before *)
  let plain_refused =
    let s = Unix.socket ~cloexec:true Unix.PF_INET Unix.SOCK_STREAM 0 in
    Fun.protect ~finally:(fun () -> Unix.close s) (fun () ->
        Unix.setsockopt s Unix.SO_REUSEADDR true;
        match Unix.bind s (Unix.ADDR_INET (Unix.inet_addr_loopback, port)) with () -> false | exception Unix.Unix_error _ -> true)
  in
  let t = for_this_machine_ () in
  hold t [ port ];
  let joined = ports t = [ port ] in
  let darwin = try let ic = Unix.open_process_in "uname -s" in let s = input_line ic in ignore (Unix.close_process_in ic); s = "Darwin" with _ -> false in
  (* where the hold joins, a connection made now lands on the HELD socket, not the stopping server's; on Linux one made as soon as that one is gone *)
  if joined && not darwin then Unix.close server;
  let queued_for_next =
    (not joined)
    ||
    let c = Unix.socket ~cloexec:true Unix.PF_INET Unix.SOCK_STREAM 0 in
    Fun.protect ~finally:(fun () -> Unix.close c) (fun () ->
        Unix.connect c (Unix.ADDR_INET (Unix.inet_addr_loopback, port));
        if darwin then Unix.close server;
        let held = List.assoc port t.held in
        match Unix.select [ held ] [] [] 1.0 with r, _, _ when r <> [] -> let a, _ = Unix.accept held in Unix.close a; true | _ -> false)
  in
  if not joined then Unix.close server;
  release_all t;
  plain_refused && queued_for_next && (joined || not darwin)
