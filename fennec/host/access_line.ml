(* What [Paw.Access.to_compact_json] writes, read again: one object with texts and numbers in it, and nothing else. *)

exception Wrong

let members text =
  let n = String.length text and at = ref 0 in
  let peek () = if !at < n then text.[!at] else raise Wrong in
  let next () = let c = peek () in incr at; c in
  let expect c = if next () <> c then raise Wrong in
  let string () =
    let b = Buffer.create 64 in
    let rec go () =
      match next () with
      | '"' -> Buffer.contents b
      | '\\' ->
        (match next () with
         | 'n' -> Buffer.add_char b '\n'
         | 'r' -> Buffer.add_char b '\r'
         | 't' -> Buffer.add_char b '\t'
         | 'u' ->
           if !at + 4 > n then raise Wrong;
           (match int_of_string_opt ("0x" ^ String.sub text !at 4) with
            | Some code when Uchar.is_valid code -> Buffer.add_utf_8_uchar b (Uchar.of_int code)
            | _ -> raise Wrong);
           at := !at + 4
         | c -> Buffer.add_char b c);
        go ()
      | c -> Buffer.add_char b c; go ()
    in
    expect '"';
    go ()
  in
  let number () =
    let from = !at in
    while !at < n && (match text.[!at] with '0' .. '9' | '.' | '-' -> true | _ -> false) do incr at done;
    match float_of_string_opt (String.sub text from (!at - from)) with Some number -> number | None -> raise Wrong
  in
  let rec go texts numbers =
    let name = string () in
    expect ':';
    let texts, numbers = if peek () = '"' then ((name, string ()) :: texts, numbers) else (texts, (name, number ()) :: numbers) in
    match next () with ',' -> go texts numbers | '}' when !at = n -> (texts, numbers) | _ -> raise Wrong
  in
  expect '{';
  go [] []

let read line : Paw.Access.t option =
  match members line with
  | exception Wrong -> None
  | texts, numbers -> (
    let text name = List.assoc_opt name texts and number name = Option.map int_of_float (List.assoc_opt name numbers) in
    match (text "method", text "path", number "status", number "dur_us", number "bytes") with
    | Some meth, Some path, Some status, Some dur_us, Some bytes ->
      Some
        { ts = Option.value (List.assoc_opt "ts" numbers) ~default:0.; meth; path; status; dur_us; bytes; ip = text "ip"; req_id = text "req_id";
          error = text "error"; version = Option.value (text "version") ~default:""; host = Option.value (text "host") ~default:"";
          referer = text "referer"; user_agent = text "user_agent" }
    | _ -> None)

let%test "what was written is read again" =
  let a =
    Paw.Access.make ~meth:"GET" ~path:"/gr\xc3\xbcn/\"a\"\\b" ~status:500 ~dur_us:1402 ~bytes:2150 ~ip:(Some "203.0.113.7") ~req_id:(Some "ab12-7")
      ~error:(Some "boom\n\t\001 \"quoted\"") ~version:"HTTP/2.0" ~host:"example.com" ~referer:(Some "https://a.example/?b={\"status\":1}") ~user_agent:(Some "x") ()
  in
  let a = { a with ts = 1_700_000_000.25 } in
  read (Paw.Access.to_compact_json a) = Some a

let%test "whatever else a line is" =
  List.for_all (fun line -> read line = None) [ ""; "{"; "{}"; "null"; {|{"method":"GET"}|}; {|{"method":"GET","path":"/","status":200,"dur_us":1,"bytes":1} x|}; {|{"method":"\u12"}|} ]
