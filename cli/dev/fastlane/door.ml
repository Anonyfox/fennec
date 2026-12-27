type visitor = { fd : Unix.file_descr; line : Buffer.t; mutable has_asked : bool }
type t = { socket : Unix.file_descr; mutable visitors : visitor list }

let open_ path =
  let socket = Unix.socket ~cloexec:true PF_UNIX SOCK_STREAM 0 in
  (try Sys.remove path with Sys_error _ -> ());
  Unix.bind socket (ADDR_UNIX path);
  Unix.chmod path 0o600;
  Unix.listen socket 64;
  Unix.set_nonblock socket;
  { socket; visitors = [] }

let waiting t = t.socket :: List.map (fun visitor -> visitor.fd) t.visitors

let leave t visitor =
  t.visitors <- List.filter (( != ) visitor) t.visitors;
  Unix.close visitor.fd

let is_gone t visitor = not (List.memq visitor t.visitors)

let to_line (request : Desk.request) =
  let text name value = (name, `String value) in
  let call what session call files = [ text "do" what; text "session" session; text "call" call; ("files", `List (List.map (fun file -> `String file) files)) ] in
  Yojson.Safe.to_string
    (`Assoc
      (match request with
       | Began { session; call = its; files } -> call "began" session its files
       | Ended { session; call = its; files } -> call "ended" session its files
       | Leaves { session } -> [ text "do" "leaves"; text "session" session ]
       | Settled -> [ text "do" "settled" ]))

let of_line line : Desk.request option =
  let open Yojson.Safe.Util in
  try
    let said = Yojson.Safe.from_string line in
    let text name = said |> member name |> to_string in
    let files () = said |> member "files" |> to_list |> List.map to_string in
    match text "do" with
    | "began" -> Some (Began { session = text "session"; call = text "call"; files = files () })
    | "ended" -> Some (Ended { session = text "session"; call = text "call"; files = files () })
    | "leaves" -> Some (Leaves { session = text "session" })
    | "settled" -> Some Settled
    | _ -> None
  with Yojson.Json_error _ | Type_error _ -> None

let%test "what is asked arrives as it was, and anything else is no question" =
  let there (request : Desk.request) = of_line (to_line request) = Some request in
  there (Began { session = "a\"\n"; call = ""; files = [ "web/ä.ml"; "b" ] }) && there (Ended { session = "_"; call = "1"; files = [] }) && there (Leaves { session = "a" }) && there Settled
  && List.for_all (fun line -> of_line line = None) [ ""; "{"; "[]"; "{}"; {|{"do":"began"}|}; {|{"do":"ended","session":"a","call":"1"}|}; {|{"do":1}|} ]

let piece = Bytes.create 65536

(* [None]: nothing yet. One that has asked and closes its end has given up. *)
let hear t visitor =
  let rec read () =
    match Unix.read visitor.fd piece 0 (Bytes.length piece) with
    | 0 -> `Closed
    | n -> Buffer.add_subbytes visitor.line piece 0 n; read ()
    | exception Unix.Unix_error ((EAGAIN | EWOULDBLOCK), _, _) -> `Open
    | exception Unix.Unix_error (EINTR, _, _) -> read ()
    | exception Unix.Unix_error _ -> `Closed
  in
  let is_open = read () = `Open in
  match String.index_opt (Buffer.contents visitor.line) '\n' with
  | Some at when not visitor.has_asked ->
    visitor.has_asked <- true;
    let request = of_line (Buffer.sub visitor.line 0 at) in
    (* who only tells something does not stay for an answer *)
    if request = None || not is_open then leave t visitor;
    request
  | _ -> if not is_open then leave t visitor; None

let requests t =
  let rec accept () =
    match Unix.accept ~cloexec:true t.socket with
    | fd, _ -> Unix.set_nonblock fd; t.visitors <- t.visitors @ [ { fd; line = Buffer.create 256; has_asked = false } ]; accept ()
    | exception Unix.Unix_error (EINTR, _, _) -> accept ()
    | exception Unix.Unix_error _ -> ()
  in
  accept ();
  List.filter_map (fun visitor -> Option.map (fun request -> (request, visitor)) (hear t visitor)) t.visitors

(* A socket takes some kilobytes at once, and the hook reads. *)
let patience = 1.

let answer t visitor text =
  if not (is_gone t visitor) then begin
    (try
       Unix.clear_nonblock visitor.fd;
       Unix.setsockopt_float visitor.fd SO_SNDTIMEO patience;
       ignore (Unix.write_substring visitor.fd text 0 (String.length text))
     with Unix.Unix_error _ -> ());
    leave t visitor
  end

type answer = Said of string | Too_late | Nobody

let ask path ~timeout (request : Desk.request) =
  let socket = Unix.socket ~cloexec:true PF_UNIX SOCK_STREAM 0 in
  Fun.protect ~finally:(fun () -> Unix.close socket) @@ fun () ->
  let until = Unix.gettimeofday () +. timeout in
  let line = to_line request ^ "\n" in
  match Unix.connect socket (ADDR_UNIX path); ignore (Unix.write_substring socket line 0 (String.length line)) with
  | exception Unix.Unix_error _ -> Nobody
  | () -> (
    match request with
    | Began _ -> Said ""
    | _ ->
      let said = Buffer.create 1024 and piece = Bytes.create 4096 in
      let rec read () =
        let left = until -. Unix.gettimeofday () in
        if left <= 0. then Too_late
        else
          match Unix.select [ socket ] [] [] left with
          | [], _, _ -> Too_late
          | _ -> (
            match Unix.read socket piece 0 (Bytes.length piece) with
            | 0 -> Said (Buffer.contents said)
            | n -> Buffer.add_subbytes said piece 0 n; read ()
            | exception Unix.Unix_error (EINTR, _, _) -> read ()
            (* it has ended meanwhile *)
            | exception Unix.Unix_error _ -> Nobody)
          | exception Unix.Unix_error (EINTR, _, _) -> read ()
      in
      read ())

let%fixture with_door f = Hunt_unit.with_files [ ("x", "") ] (fun dir -> let path = Filename.concat dir "door" in let t = open_ path in Fun.protect ~finally:(fun () -> List.iter Unix.close (waiting t)) (fun () -> f path t))

let%fixture rec first t = match requests t with [] -> ignore (Unix.select (waiting t) [] [] 2.); first t | some -> some

let%test "a hook asks and is answered, with a long text too [budget 500ms: two threads of work]" =
  with_door @@ fun path t ->
  let long = String.make 200_000 'x' in
  let hook = Domain.spawn (fun () -> let told = ask path ~timeout:2. (Began { session = "a"; call = "1"; files = [] }) in (told, ask path ~timeout:2. Settled)) in
  let rec serve seen = List.fold_left (fun seen (request, visitor) -> (if request = Desk.Settled then answer t visitor long); request :: seen) seen (first t) |> fun seen -> if List.mem Desk.Settled seen then seen else serve seen in
  let seen = serve [] in
  Domain.join hook = (Said "", Said long) && List.length seen = 2 && t.visitors = []

let%test "who gives up is gone, and where nobody listens there is nobody" =
  with_door @@ fun path t ->
  let late = ask path ~timeout:0.01 Settled in
  let visitor = snd (List.hd (first t)) in
  ignore (requests t);
  late = Too_late && is_gone t visitor && ask (path ^ "-none") ~timeout:1. Settled = Nobody
