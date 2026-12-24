(* One call, one connection. The client of hunt is for tests only; this one is for servers, over {!Dial}. *)

type response = { status : int; headers : (string * string) list; body : string }

let is name (k, _) = String.lowercase_ascii k = String.lowercase_ascii name
let header_get headers name = Option.map snd (List.find_opt (is name) headers)
let wrong fmt = Printf.ksprintf failwith fmt

let split_at chars text =
  let n = String.length text in
  let rec from i = if i < n && not (String.contains chars text.[i]) then from (i + 1) else i in
  let i = from 0 in
  (String.sub text 0 i, String.sub text i (n - i))

(* ──── where a URL leads to ──── *)

type place = { secure : bool; host : string; port : int; authority : string; target : string }

(* What stands behind the host may be a secret, and so may the user before it: no sentence has them. *)
let place url =
  if String.exists (fun c -> c < ' ' || c = '\x7f') url then wrong "a URL to call has no line break in it, and no other control character";
  let scheme, rest = split_at ":" url in
  let secure =
    match String.lowercase_ascii scheme with
    | "https" when String.starts_with ~prefix:"://" rest -> true
    | "http" when String.starts_with ~prefix:"://" rest -> false
    | _ -> wrong "a URL to call begins with https:// or http://, and this one with %S" (fst (split_at ":/?#@" url))
  in
  let server, behind = split_at "/?#" (String.sub rest 3 (String.length rest - 3)) in
  if String.contains server '@' then wrong "a URL to call has no user in it: that belongs into the header Authorization";
  let host, port =
    match String.rindex_opt server ':' with
    | Some i when not (String.contains_from server i ']') -> (String.sub server 0 i, String.sub server (i + 1) (String.length server - i - 1))
    | _ -> (server, "")
  in
  if host = "" || String.exists (fun c -> c <= ' ' || c > '~') host then wrong "%S is no host that can be called (one with other letters is written as xn--…)" host;
  let usual = if secure then 443 else 80 in
  let port =
    match int_of_string_opt port with
    | Some n when n > 0 && n < 65536 -> n
    | None when port = "" -> usual
    | _ -> wrong "%S is no port, in a URL for %s" port host
  in
  let target = fst (split_at "#" behind) in
  let encoded c = if c = ' ' || c > '~' then Printf.sprintf "%%%02X" (Char.code c) else String.make 1 c in
  { secure;
    host = (if host.[0] = '[' then String.sub host 1 (String.length host - 2) else host);
    port;
    authority = (if port = usual then host else Printf.sprintf "%s:%d" host port);
    target = (if String.starts_with ~prefix:"/" target then "" else "/") ^ String.concat "" (List.map encoded (List.of_seq (String.to_seq target))) }

(* ──── what is asked ──── *)

(* What belongs to the connection is said here and nowhere else. *)
let ours header = List.exists (fun name -> is name header) [ "Connection"; "Content-Length"; "Transfer-Encoding" ]

let asked place ~meth ~headers ~body =
  let unless_given name value = if List.exists (is name) headers then [] else [ (name, value) ] in
  let headers =
    unless_given "Host" place.authority
    @ unless_given "User-Agent" "fennec-paw" (* Let's Encrypt answers nobody without one *)
    @ List.filter (fun header -> not (ours header)) headers
    @ [ ("Connection", "close") ]
    @ if body = "" && (meth = "GET" || meth = "HEAD") then [] else [ ("Content-Length", string_of_int (String.length body)) ]
  in
  let word text = text <> "" && String.for_all (fun c -> c > ' ' && c <= '~' && c <> ':') text in
  if not (word meth) then wrong "%S is no method" meth;
  let line (name, value) =
    if not (word name) then wrong "%S is no name of a header" name;
    if String.exists (fun c -> c = '\r' || c = '\n' || c = '\000') value then wrong "the header %s has a line break in it" name;
    Printf.sprintf "%s: %s\r\n" name value
  in
  String.concat "" ((Printf.sprintf "%s %s HTTP/1.1\r\n" meth place.target :: List.map line headers) @ [ "\r\n"; body ])

(* ──── what is answered ──── *)

let most_head = 64 * 1024

let answer server ~meth ~at_most =
  let fail fmt = Dial.fail server fmt in
  let input = Eio.Buf_read.of_flow ~max_size:most_head (Dial.flow server) in
  let line () = try Eio.Buf_read.line input with Eio.Buf_read.Buffer_limit_exceeded -> fail "sends a line of more than %d KB" (most_head / 1024) in
  let head_line () =
    let line = try line () with End_of_file -> fail "has ended the connection without an answer" in
    if Eio.Buf_read.consumed_bytes input > most_head then fail "sends more than %d KB of headers" (most_head / 1024);
    line
  in
  let rec head () =
    let first = head_line () in
    let status =
      match Scanf.sscanf_opt first "HTTP/1.%_d %3d" Fun.id with
      | Some status when status >= 100 -> status
      | _ -> fail "speaks no HTTP here: it begins with %S" (String.sub first 0 (min 40 (String.length first)))
    in
    let rec fields before =
      match split_at ":" (head_line ()) with
      | "", "" -> List.rev before
      | _, "" -> fields before
      | name, value -> fields ((String.trim name, String.trim (String.sub value 1 (String.length value - 1))) :: before)
    in
    let headers = fields [] in
    (* an answer on the way: the server has seen the call, or has a hint for the browser *)
    if status < 200 && status <> 101 then head () else (status, headers)
  in
  let status, headers = head () in
  let body = Buffer.create 1024 in
  let has_room many = if many > at_most - Buffer.length body then fail "has an answer of more than %d bytes, which is all that is taken here" at_most in
  let rec take many =
    if many > 0 then begin
      Eio.Buf_read.ensure input 1;
      let next = Eio.Buf_read.peek input in
      let some = min many (Cstruct.length next) in
      has_room some;
      Buffer.add_string body (Cstruct.to_string next ~len:some);
      Eio.Buf_read.consume input some;
      take (many - some)
    end
  in
  let rec chunks () =
    let size = String.trim (fst (split_at ";" (line ()))) in
    match int_of_string_opt ("0x" ^ size) with
    | Some 0 -> ()
    | Some many when many > 0 ->
      has_room many;
      take many;
      if line () <> "" then fail "sends a chunk that is longer than it says";
      chunks ()
    | _ -> fail "sends a chunk without a length: %S" size
  in
  let cut_off all = fail "has cut off its answer, after %d%s bytes" (Buffer.length body) all in
  let every name = List.concat_map (fun (_, value) -> List.map String.trim (String.split_on_char ',' value)) (List.filter (is name) headers) in
  (match (List.map String.lowercase_ascii (every "Transfer-Encoding"), List.sort_uniq compare (every "Content-Length")) with
  | _ when meth = "HEAD" || status < 200 || status = 204 || status = 304 -> ()
  | [ "chunked" ], _ -> ( try chunks () with End_of_file -> cut_off "")
  | _ :: _ as codings, _ -> fail "sends its answer as %s, which is not understood here" (String.concat ", " codings)
  | [], [] -> ( try take max_int with End_of_file -> ())
  | [], lengths -> (
    match List.map int_of_string_opt lengths with
    | [ Some many ] when many >= 0 -> has_room many; ( try take many with End_of_file -> cut_off (Printf.sprintf " of %d" many))
    | _ -> fail "sends an answer without a length: %S" (String.concat ", " lengths)));
  { status; headers; body = Buffer.contents body }

let request ~net ?authenticator ?patience ?(at_most = 8 * 1024 * 1024) ~meth ?(headers = []) ?(body = "") url =
  let place = place url in
  let asked = asked place ~meth ~headers ~body in
  Dial.connect ~net ?patience ~host:place.host ~port:place.port @@ fun server ->
  let server = if place.secure then Dial.secure ?authenticator server else server in
  (* it may answer before it has taken all, and take no more *)
  Eio.Fiber.first
    (fun () -> (try Eio.Flow.copy_string asked (Dial.flow server) with Eio.Io _ -> ()); Eio.Fiber.await_cancel ())
    (fun () -> answer server ~meth ~at_most)

(* ──── tests ──── *)

(* what comes of calling a server that says [says], whatever it is asked, and does not end the connection unless it [ends] *)
let%fixture told_ ?(ends = false) ?(patience = 5.) ?at_most ?(meth = "GET") says =
  let serves flow =
    ignore (Eio.Flow.single_read flow (Cstruct.create 4096));
    Eio.Flow.copy_string says flow;
    if not ends then Eio.Fiber.await_cancel ()
  in
  Test_server.run serves @@ fun ~net ~port ->
  match request ~net ~patience ?at_most ~meth (Printf.sprintf "http://127.0.0.1:%d/" port) with
  | { status; body; _ } -> Printf.sprintf "%d %S" status body
  | exception Failure why -> (
    let named = Printf.sprintf "127.0.0.1:%d " port in
    match Hunt_unit.contains why named with true -> String.sub why (String.length named) (String.length why - String.length named) | false -> why)

let%test_unit "an answer is read to its end, wherever that is [budget 500ms: real connections]" =
  let says what ?ends ?meth ~expected answer = Hunt_unit.check_eq what ~expected ~got:(told_ ?ends ?meth ("HTTP/1.1 " ^ answer)) in
  says "with a length" ~expected:{|200 "ok"|} "200 OK\r\nContent-Length: 2\r\n\r\nok";
  says "told twice" ~expected:{|200 "ok"|} "200 OK\r\ncontent-length: 2, 2\r\n\r\nok";
  says "in chunks" ~expected:{|200 "hello world"|} "200 OK\r\nTransfer-Encoding: Chunked\r\n\r\n5;x=y\r\nhello\r\n6 \r\n world\r\n0\r\nSum: 1\r\n\r\n";
  says "until the end" ~ends:true ~expected:{|200 "to here"|} "200\r\n\r\nto here";
  says "after others" ~expected:{|200 "ok"|} "100 Continue\r\n\r\nHTTP/1.1 103 Early Hints\r\nLink: </a.css>\r\n\r\nHTTP/1.1 200 OK\r\nContent-Length: 2\r\n\r\nok";
  says "with nothing in it" ~expected:{|204 ""|} "204 No Content\r\n\r\n";
  says "nothing new" ~expected:{|304 ""|} "304 Not Modified\r\nContent-Length: 5\r\n\r\n";
  says "only its head" ~meth:"HEAD" ~expected:{|200 ""|} "200 OK\r\nContent-Length: 5\r\n\r\n";
  says "that it is not there" ~expected:{|404 "no"|} "404 Not Found\r\nContent-Length: 2\r\n\r\nno"

let%test_unit "one that is not whole is none, and says why [budget 1s: real connections]" =
  let says what ?ends ?patience ?at_most ~expected answer = Hunt_unit.check_eq what ~expected ~got:(told_ ?ends ?patience ?at_most answer) in
  let ok = "HTTP/1.1 200 OK\r\n" and ends = true in
  let chunked = ok ^ "Transfer-Encoding: chunked\r\n\r\n" and room = "has an answer of more than 10 bytes, which is all that is taken here" in
  says "nothing" ~ends "" ~expected:"has ended the connection without an answer";
  says "nothing, and stays" ~patience:0.02 "" ~expected:"has sent nothing for 0.02 s";
  says "half of the head" ~ends (ok ^ "Content-Le") ~expected:"has ended the connection without an answer";
  says "half of it" ~ends (ok ^ "Content-Length: 500\r\n\r\n{\"token\":") ~expected:"has cut off its answer, after 9 of 500 bytes";
  says "half of a chunk" ~ends (chunked ^ "5\r\nhello\r\n6\r\n wo") ~expected:"has cut off its answer, after 8 bytes";
  says "no last chunk" ~ends (chunked ^ "5\r\nhello\r\n") ~expected:"has cut off its answer, after 5 bytes";
  says "too much, as it says" ~at_most:10 (ok ^ "Content-Length: 11\r\n\r\n") ~expected:room;
  says "too much in chunks" ~at_most:10 (chunked ^ "5\r\nhello\r\nffffff\r\n") ~expected:room;
  says "too much without a word" ~at_most:10 (ok ^ "\r\nhello world") ~expected:room;
  says "two lengths" (ok ^ "Content-Length: 5\r\nContent-Length: 6\r\n\r\n") ~expected:{|sends an answer without a length: "5, 6"|};
  says "no length" (ok ^ "Content-Length: many\r\n\r\n") ~expected:{|sends an answer without a length: "many"|};
  says "a chunk without one" (chunked ^ "hello\r\n") ~expected:{|sends a chunk without a length: "hello"|};
  says "a longer chunk" (chunked ^ "2\r\nhello\r\n") ~expected:"sends a chunk that is longer than it says";
  says "packed" (ok ^ "Transfer-Encoding: gzip, chunked\r\n\r\n") ~expected:"sends its answer as gzip, chunked, which is not understood here";
  says "of another protocol" "220 mail.example.com ESMTP\r\n" ~expected:{|speaks no HTTP here: it begins with "220 mail.example.com ESMTP"|};
  says "headers without an end" (ok ^ String.concat "" (List.init 9 (fun _ -> "A: " ^ String.make 8000 'a' ^ "\r\n"))) ~expected:"sends more than 64 KB of headers";
  says "a line without an end" (ok ^ "A: " ^ String.make 70_000 'a') ~expected:"sends a line of more than 64 KB";
  says "hints without an end" (String.concat "" (List.init 3000 (fun _ -> "HTTP/1.1 103 Early\r\n\r\n"))) ~expected:"sends more than 64 KB of headers"

let%test_unit "one that has come counts, also when the server takes no more [budget 500ms: ten megabytes that nobody takes]" =
  let serves flow = Eio.Flow.copy_string "HTTP/1.1 413 Too Large\r\nContent-Length: 0\r\n\r\n" flow; Eio.Fiber.await_cancel () in
  Test_server.run serves @@ fun ~net ~port ->
  let answer = request ~net ~meth:"PUT" ~body:(String.make 10_000_000 'x') (Printf.sprintf "http://127.0.0.1:%d/" port) in
  Hunt_unit.check "it does not wait for the rest to go" (answer.status = 413)

let%test_unit "where a URL leads to" =
  let look url = match place url with
    | { secure; host; port; authority; target } -> Printf.sprintf "%s %s %d %s %s" (if secure then "TLS" else "plain") host port authority target
    | exception Failure why -> why
  in
  let leads url expected = Hunt_unit.check_eq url ~expected ~got:(look url) in
  leads "https://example.com" "TLS example.com 443 example.com /";
  leads "HTTP://example.com:8080/a?b=c#d" "plain example.com 8080 example.com:8080 /a?b=c";
  leads "https://example.com?x=1" "TLS example.com 443 example.com /?x=1";
  leads "https://example.com:/a:b/@c" "TLS example.com 443 example.com /a:b/@c";
  leads "http://[::1]:8080/a" "plain ::1 8080 [::1]:8080 /a";
  leads "https://[2001:db8::1]" "TLS 2001:db8::1 443 [2001:db8::1] /";
  leads "https://example.com/two words/é" "TLS example.com 443 example.com /two%20words/%C3%A9";
  let wants = "a URL to call begins with https:// or http://, and this one with " in
  leads "example.com/a?key=secret" (wants ^ {|"example.com"|});
  leads "ftp://example.com" (wants ^ {|"ftp"|});
  leads "https:/example.com" (wants ^ {|"https"|});
  leads "me:secret@example.com" (wants ^ {|"me"|});
  leads "https://me:secret@example.com/" "a URL to call has no user in it: that belongs into the header Authorization";
  leads "https://example.com:http/" {|"http" is no port, in a URL for example.com|};
  leads "https:///a" {|"" is no host that can be called (one with other letters is written as xn--…)|};
  leads "https://example.com/a\r\nX: y" "a URL to call has no line break in it, and no other control character"

let%test_unit "what is asked" =
  let ask ?(meth = "GET") ?(headers = []) ?(body = "") () = asked (place "https://example.com:8443/a") ~meth ~headers ~body in
  Hunt_unit.check_eq "nothing said" ~got:(ask ())
    ~expected:"GET /a HTTP/1.1\r\nHost: example.com:8443\r\nUser-Agent: fennec-paw\r\nConnection: close\r\n\r\n";
  Hunt_unit.check_eq "each header once" ~got:(ask ~meth:"POST" ~headers:[ ("user-agent", "shop"); ("content-length", "7"); ("X-Id", "1") ] ~body:"{}" ())
    ~expected:"POST /a HTTP/1.1\r\nHost: example.com:8443\r\nuser-agent: shop\r\nX-Id: 1\r\nConnection: close\r\nContent-Length: 2\r\n\r\n{}";
  Hunt_unit.check "a POST with nothing in it says so" (Hunt_unit.contains (ask ~meth:"POST" ()) "Content-Length: 0\r\n");
  let refused what words ask = Hunt_unit.check_raises what (fun e -> e = Failure words) ask in
  refused "a header in a header" "the header X-Id has a line break in it" (ask ~headers:[ ("X-Id", "1\r\nX-Admin: 1") ]);
  refused "a header in a name" {|"X-Id: 1\r\nX-Admin" is no name of a header|} (ask ~headers:[ ("X-Id: 1\r\nX-Admin", "1") ]);
  refused "a method that is none" {|"GET /admin HTTP/1.1\r\nX:" is no method|} (ask ~meth:"GET /admin HTTP/1.1\r\nX:")
