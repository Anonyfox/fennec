type 'a one = { what : 'a; pid : int; said : Buffer.t; ear : Unix.file_descr }
type 'a t = { most : int; mutable running : 'a one list }
type ending = { ok : bool; said : string }

let create ~most = { most; running = [] }
let has_room t = List.length t.running < t.most
let is_empty t = t.running = []
let nothing = lazy (Unix.openfile "/dev/null" [ O_RDWR; O_CLOEXEC ] 0)

let start t what ~folder ?(env = Unix.environment ()) ?output words =
  let out = match output with Some file -> Unix.openfile file [ O_WRONLY; O_CREAT; O_TRUNC; O_CLOEXEC ] 0o644 | None -> Lazy.force nothing in
  let ear, mouth = Unix.pipe ~cloexec:true () in
  (* a program starts where its parent is, and this parent does nothing else meanwhile *)
  let here = Unix.getcwd () in
  let pid =
    Fun.protect
      ~finally:(fun () -> Unix.chdir here; Unix.close mouth; if output <> None then Unix.close out)
      (fun () -> Unix.chdir folder; Unix.create_process_env (List.hd words) (Array.of_list words) env (Lazy.force nothing) out mouth)
  in
  Unix.set_nonblock ear;
  t.running <- { what; pid; said = Buffer.create 16; ear } :: t.running

let waiting t = List.map (fun one -> one.ear) t.running
let piece = Bytes.create 65536

let rec hear (one : _ one) =
  match Unix.read one.ear piece 0 (Bytes.length piece) with
  | 0 -> true
  | n -> Buffer.add_subbytes one.said piece 0 n; hear one
  | exception Unix.Unix_error ((EAGAIN | EWOULDBLOCK), _, _) -> false
  | exception Unix.Unix_error (EINTR, _, _) -> hear one

let rec reap pid = match Unix.waitpid [] pid with _, status -> status | exception Unix.Unix_error (EINTR, _, _) -> reap pid

let ended t =
  let over, running = List.partition hear t.running in
  t.running <- running;
  List.rev_map (fun (one : _ one) -> Unix.close one.ear; (one.what, { ok = reap one.pid = WEXITED 0; said = Buffer.contents one.said })) over

let stop t unwanted =
  let over, running = List.partition (fun one -> unwanted one.what) t.running in
  t.running <- running;
  List.iter (fun one -> (try Unix.kill one.pid Sys.sigkill with Unix.Unix_error _ -> ()); Unix.close one.ear; ignore (reap one.pid)) over

let%test "several at once, each with what it said and how it ended [budget 500ms: starts programs]" =
  let t = create ~most:3 in
  List.iter (fun (what, line) -> start t what ~folder:"/" [ "/bin/sh"; "-c"; line ]) [ ("slow", "sleep 5"); ("wrong", "pwd >&2; exit 3"); ("right", "true") ];
  let full = not (has_room t) in
  let rec all found = if List.length found = 2 then found else (ignore (Unix.select (waiting t) [] [] 2.); all (ended t @ found)) in
  let found = List.sort compare (all []) in
  stop t (( = ) "slow");
  full && found = [ ("right", { ok = true; said = "" }); ("wrong", { ok = false; said = "/\n" }) ] && is_empty t
