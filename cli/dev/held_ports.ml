(* The dev ports, held by the supervisor across server restarts.

   A restart used to close the server's listening sockets with the process, so for the moment between
   the old server's exit and the new one's bind, every connection — the reload the browser fires, the
   livereload socket reconnecting, an agent's probe — was refused and had to retry on a timer. The
   supervisor now binds each dev port ONCE and hands the very same socket to every server it spawns
   ([FENNEC_LISTEN_FDS], see {!Paw.Dev_proto}): a connection made during a restart waits in the
   kernel's backlog and is accepted by the new server the moment it is up.

   The sockets stay close-on-exec, so no other child (dune, the workers) inherits a port; they are
   made inheritable only for the one spawn of the server ({!inheritable}). *)

type t = { mutable held : (int * Unix.file_descr) list }

let create () = { held = [] }

(* a Unix fd IS its int; the stdlib only hides the type *)
let int_of_fd (fd : Unix.file_descr) : int = Obj.magic fd

let bind_port port =
  match Unix.socket ~cloexec:true Unix.PF_INET Unix.SOCK_STREAM 0 with
  | exception Unix.Unix_error _ -> None
  | fd -> (
    try
      Unix.setsockopt fd Unix.SO_REUSEADDR true;
      Unix.bind fd (Unix.ADDR_INET (Unix.inet_addr_loopback, port));
      Unix.listen fd 128;
      Some fd
    with Unix.Unix_error _ ->
      (* held by something else: the server binds it itself and reports a conflict the usual way *)
      (try Unix.close fd with Unix.Unix_error _ -> ());
      None)

let hold t ports =
  let ports = List.sort_uniq compare ports in
  let keep, release = List.partition (fun (p, _) -> List.mem p ports) t.held in
  List.iter (fun (_, fd) -> try Unix.close fd with Unix.Unix_error _ -> ()) release;
  let fresh = List.filter_map (fun p -> if List.mem_assoc p keep then None else Option.map (fun fd -> (p, fd)) (bind_port p)) ports in
  t.held <- keep @ fresh

let ports t = List.map fst t.held
let env_value t = Paw.Dev_proto.encode_listen_fds (List.map (fun (p, fd) -> (p, int_of_fd fd)) t.held)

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

let%test "hold binds each port once, keeps it across calls, and releases a port no longer wanted" =
  let t = create () in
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
  let reusable = match bind_port b with Some fd -> Unix.close fd; true | None -> false in
  let encoded = Paw.Dev_proto.parse_listen_fds (env_value t) = [ (a, int_of_fd first) ] in
  release_all t;
  kept && reusable && encoded && ports t = []
