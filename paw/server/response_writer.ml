(* Puts an answer on the wire: one that is in memory, a file, or what is made while it is sent. *)

(* the bytes go directly to the buffer — no per-line Printf.sprintf allocation *)
let put = Eio.Buf_write.string

(* defang CR/LF in a header value so no paw can split the response by reflecting client
   input into a header (header injection / response splitting). The common case has no
   control byte, so we only allocate when one is present. *)
let harmless v =
  let ends c = c = '\r' || c = '\n' || c = '\000' in
  if String.exists ends v then String.map (fun c -> if ends c then ' ' else c) v
  else v

(* a name as well, which has no colon and no space either *)
let harmless_name k =
  let ends = function '\000' .. ' ' | ':' | '\x7f' -> true | _ -> false in
  if String.exists ends k then String.map (fun c -> if ends c then '-' else c) k else k

let put_header w k v = put w (harmless_name k); put w ": "; put w (harmless v); put w "\r\n"

let head w ~status ~headers ~keep_alive =
  put w "HTTP/1.1 "; put w (string_of_int status); put w " "; put w (Http.reason_phrase status); put w "\r\n";
  List.iter (fun (k, v) -> put_header w k v) headers;
  put w "connection: "; put w (if keep_alive then "keep-alive" else "close"); put w "\r\n\r\n"

let whole (w : Eio.Buf_write.t) (resp : Http.response) ~keep_alive =
  let has_body = Http.has_body resp.status in
  (* Responder has said how long it is; what does not come from there, as a 400, has not *)
  let headers =
    if (not has_body) || Headers.mem resp.headers "content-length" then resp.headers
    else resp.headers @ [ ("content-length", string_of_int (String.length resp.body)) ]
  in
  head w ~status:resp.status ~headers ~keep_alive;
  if has_body then put w resp.body

(* ──── what is not in memory ──── *)

type ended = Whole | Cut of string option | Nothing of (exn * Printexc.raw_backtrace) option | Refused of string

let at_once = 64 * 1024

(* A name that a visitor has written can be in it: it must not lead out of its folder, and to the system a path ends at a NUL. *)
let leads_out path = String.contains path '\000' || List.mem ".." (String.split_on_char '/' path)

(* What is there but cannot be opened is a failure, of the rights or for want of files. All else is no file. *)
let opened ~sw ~fs path =
  match Eio.Path.open_in ~sw Eio.Path.(fs / path) with
  | exception (Eio.Io _ as e) -> let backtrace = Printexc.get_raw_backtrace () in Error (if Sys.file_exists path then Some (e, backtrace) else None)
  | file -> (
    match Eio.File.stat file with
    | { kind = `Regular_file; size; _ } -> Ok (file, Optint.Int63.to_int size)
    | _ -> Error None)

(* So much of it as was there when the client was told its size: a log may grow meanwhile, and that must not run into the next answer. *)
let send file flow ~size ~sent =
  let buffer = Cstruct.create (min size at_once) in
  let rec go left =
    if left = 0 then Whole
    else
      match Eio.Flow.single_read file (Cstruct.sub buffer 0 (min left (Cstruct.length buffer))) with
      | exception End_of_file -> Cut (Some "the file became shorter while it was sent")
      | exception (Eio.Io _ as e) -> Cut (Some (Access.failure e (Printexc.get_raw_backtrace ())))
      | n ->
        Eio.Flow.write flow [ Cstruct.sub buffer 0 n ];
        sent := !sent + n;
        go (left - n)
  in
  go size

let stream w flow ~fs ~(req : Http.request) ~(resp : Http.response) ~keep_alive ~sent (stream : Conn.stream) =
  let has_body = req.meth <> Http.HEAD in
  let head ?(keep_alive = keep_alive) content_type more =
    head w ~status:resp.status ~headers:(more @ Headers.put (Headers.delete resp.headers "content-length") "content-type" content_type) ~keep_alive;
    Eio.Buf_write.flush w
  in
  match stream with
  | _ when not (Http.has_body resp.status) -> whole w resp ~keep_alive; Eio.Buf_write.flush w; Whole
  | File (path, _) when leads_out path ->
    Refused (Printf.sprintf "send_file does not send %S: a path with \"..\" or a NUL in it could lead out of its folder" path)
  | File (path, content_type) -> (
    Eio.Switch.run @@ fun sw ->
    match opened ~sw ~fs path with
    | Error why -> Nothing why
    | Ok (file, size) ->
      head content_type [ ("content-length", string_of_int size) ];
      if has_body then send file flow ~size ~sent else Whole)
  | Chunked (content_type, produce) -> (
    (* HTTP/1.0 has no chunks: there a body ends with its connection *)
    let in_chunks = req.version <> "HTTP/1.0" in
    head content_type ~keep_alive:(keep_alive && in_chunks) (if in_chunks then [ ("transfer-encoding", "chunked") ] else []);
    let emit s =
      if s <> "" then begin
        if in_chunks then begin put w (Printf.sprintf "%x\r\n" (String.length s)); put w s; put w "\r\n" end else put w s;
        Eio.Buf_write.flush w;
        sent := !sent + String.length s
      end
    in
    match if has_body then produce emit with
    | () ->
      if in_chunks && has_body then begin put w "0\r\n\r\n"; Eio.Buf_write.flush w end;
      if in_chunks then Whole else Cut None
    | exception e ->
      let why = Access.failure e (Printexc.get_raw_backtrace ()) in
      Eio.Fiber.check (); (* the client is gone *)
      (* without the last chunk, so that the client does not take it for all *)
      Cut (Some why))

(* ──── tests ──── *)

(* what goes over the wire for this stream, how it has ended, and the bytes that were counted; [meanwhile] runs before each write *)
let%fixture sent_ ?(meth = Http.GET) ?(version = "HTTP/1.1") ?(status = 200) ?(meanwhile = ignore) of_ =
  Eio_main.run @@ fun env ->
  let wire = Buffer.create 100 and sent = ref 0 in
  let module Wire = struct
    type t = unit
    let single_write () what = meanwhile (); List.iter (fun part -> Buffer.add_string wire (Cstruct.to_string part)) what; Cstruct.lenv what
    let copy () ~src:_ = ()
  end in
  let flow = Eio.Resource.T ((), Eio.Flow.Pi.sink (module Wire)) in
  let req = Http.make_request ~meth ~path:"/" ~version () and resp = { Http.status; headers = [ ("x-own", "1") ]; body = "" } in
  let ended = Eio.Buf_write.with_flow flow (fun w -> stream w flow ~fs:(Eio.Stdenv.fs env) ~req ~resp ~keep_alive:true ~sent of_) in
  (Buffer.contents wire, ended, !sent)

let%fixture body_ wire =
  let rec from i = if String.sub wire i 4 = "\r\n\r\n" then String.sub wire (i + 4) (String.length wire - i - 4) else from (i + 1) in
  from 0

let%fixture head_has_ line wire = List.mem line (String.split_on_char '\n' wire |> List.map String.trim)

let%test "neither a value nor a name of a header begins another one" =
  let header k v = let b = Buffer.create 100 in Eio_main.run (fun _ -> Eio.Buf_write.with_flow (Eio.Flow.buffer_sink b) (fun w -> put_header w k v)); Buffer.contents b in
  header "x-tag" "a\r\nset-cookie: b" = "x-tag: a  set-cookie: b\r\n"
  && header "x-a: b\r\nset-cookie" "c" = "x-a--b--set-cookie: c\r\n"

let%fixture a_file_ content use =
  let path = Filename.temp_file "paw" ".txt" in
  Out_channel.with_open_bin path (fun out -> output_string out content);
  Fun.protect ~finally:(fun () -> if Sys.file_exists path then Sys.remove path) (fun () -> use path)

let%test_unit "a file is sent as it is, with its size" =
  let large = String.init 200_000 (fun i -> Char.chr (i mod 256)) in
  a_file_ large (fun path ->
      let wire, ended, sent = sent_ (File (path, "text/csv")) in
      Hunt_unit.check "all of it" (body_ wire = large && ended = Whole && sent = 200_000);
      Hunt_unit.check "its head" (List.for_all (fun line -> head_has_ line wire) [ "HTTP/1.1 200 OK"; "content-length: 200000"; "content-type: text/csv"; "x-own: 1"; "connection: keep-alive" ]);
      let wire, ended, sent = sent_ ~meth:HEAD (File (path, "text/csv")) in
      Hunt_unit.check "to HEAD only that" (body_ wire = "" && head_has_ "content-length: 200000" wire && ended = Whole && sent = 0))

let%test_unit "a file that changes while it is sent does not run into the next answer" =
  let append path () = Out_channel.with_open_gen [ Open_append; Open_binary ] 0o600 path (fun out -> output_string out "more") in
  a_file_ "a log" (fun path ->
      let wire, ended, _ = sent_ ~meanwhile:(append path) (File (path, "text/plain")) in
      Hunt_unit.check "what was there" (body_ wire = "a log" && ended = Whole));
  a_file_ (String.make 100_000 'x') (fun path ->
      let _, ended, sent = sent_ ~meanwhile:(fun () -> Unix.truncate path 10) (File (path, "text/plain")) in
      Hunt_unit.check "the connection is closed when something is missing" (match ended with Cut (Some _) -> sent < 100_000 | _ -> false))

let%test_unit "of what cannot be sent there is not even a head" =
  let nothing what path expected = Hunt_unit.check what (match sent_ (File (path, "text/plain")) with "", Nothing why, 0 -> Option.is_some why = expected | _ -> false) in
  nothing "no such file" "/no/such/file" false;
  nothing "a directory" (Filename.get_temp_dir_name ()) false;
  a_file_ "secret" (fun path ->
      let refused path = Hunt_unit.check path (match sent_ (File (path, "text/plain")) with "", Refused _, 0 -> true | _ -> false) in
      refused (Filename.concat (Filename.dirname path) (Filename.concat "x/.." (Filename.basename path)));
      refused (path ^ "\000.png");
      Unix.chmod path 0;
      if Unix.getuid () <> 0 then nothing "one that may not be read is a failure" path true)

let%test_unit "chunks end with an empty one, and what fails in between ends without it" =
  let hello emit = emit "hello"; emit ""; emit " world" in
  let wire, ended, sent = sent_ (Chunked ("text/plain", hello)) in
  Hunt_unit.check "whole" (body_ wire = "5\r\nhello\r\n6\r\n world\r\n0\r\n\r\n" && head_has_ "transfer-encoding: chunked" wire && ended = Whole && sent = 11);
  let wire, ended, _ = sent_ (Chunked ("text/plain", fun emit -> emit "hello"; failwith "the disk is full")) in
  Hunt_unit.check "cut" (body_ wire = "5\r\nhello\r\n" && match ended with Cut (Some why) -> String.starts_with ~prefix:"Failure" why | _ -> false);
  let made = ref false in
  let wire, ended, _ = sent_ ~meth:HEAD (Chunked ("text/plain", fun _ -> made := true)) in
  Hunt_unit.check "to HEAD nothing is made" (body_ wire = "" && ended = Whole && not !made);
  let wire, ended, _ = sent_ ~version:"HTTP/1.0" (Chunked ("text/plain", hello)) in
  Hunt_unit.check "HTTP/1.0 has no chunks" (body_ wire = "hello world" && (not (head_has_ "transfer-encoding: chunked" wire)) && head_has_ "connection: close" wire && ended = Cut None);
  let wire, ended, sent = sent_ ~status:304 (Chunked ("text/plain", hello)) in
  Hunt_unit.check "of a 304 there is only the head" (wire = "HTTP/1.1 304 Not Modified\r\nx-own: 1\r\nconnection: keep-alive\r\n\r\n" && ended = Whole && sent = 0)
