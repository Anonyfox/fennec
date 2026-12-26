(* What only the browser's side does, run by node.

   A handler or a fetcher in a browser's bundle can be read by everybody. The ppx keeps them out of it in web/; from another
   library, whose copy for the browser is made without the ppx, they arrive, and are refused there. *)

let refused what ~saying give =
  match give () with
  | exception Failure said when String.starts_with ~prefix:saying said -> print_endline ("  ok   " ^ what)
  | exception e ->
      print_endline ("FAIL " ^ what ^ ": " ^ Printexc.to_string e);
      exit 1
  | () ->
      print_endline ("FAIL " ^ what ^ ": it was taken");
      exit 1

let () =
  refused "the fetcher of a Data.local" ~saying:"fur: the server's fetcher of weather is in the browser's bundle" (fun () ->
      ignore (Fur.Data.local "weather" ~fallback:"" (Fur.Data.Server_only.fn (fun () -> "sun"))));
  refused "the handler of a method" ~saying:"fennec: the handler of the method \"add_note\" is in the browser's bundle" (fun () ->
      ignore (Rpc.method_ "add_note" ~args:Sift.(a1 string) ~result:Sift.string ~server:(fun _ text -> text) ()));

  (* a link to a page, and what that page reads of it *)
  let read = ref None and tag = "AC/DC gr\195\188n" in
  let router = Fur.Router.(make () |> page "/tags/:tag" (fun () -> read := Fur.param "tag"; fun () -> Fur.text "")) in
  Fur.Router.activate router;
  Fur.Router.set_path router (Fur.p "/tags/%s" tag);
  ignore (Fur.to_html (Fur.outlet ()));
  if (Fur.pathname (), !read) <> ("/tags/AC%2FDC%20gr%C3%BCn", Some tag) then (print_endline "FAIL a name in a path is another one here"; exit 1);
  print_endline "  ok   a name in a path is what it is on the server";

  (* an [int] has 32 bits here, and what a server counts may have more *)
  let half = {|{"$type":"Timestamp","$value":[4294967295,1]}|} in
  (match Fennec_ddp.Ejson.decode ("[3000000000,-3000000000,2147483647,1700000000123," ^ half ^ "]") with
  | Bson.Array [ Int64 3_000_000_000L; Int64 -3_000_000_000L; Int 2147483647; Int64 1_700_000_000_123L; stamp ] when Fennec_ddp.Ejson.encode stamp = half ->
      print_endline "  ok   a whole number arrives as it was sent"
  | other -> print_endline ("FAIL a whole number arrives as another one: " ^ Fennec_ddp.Ejson.encode other); exit 1);

  let eval source = Fur_js.(call (Jsoo_runtime.Js.pure_js_expr "globalThis") "eval" [| text source |]) in
  let js source = ignore (eval source) in

  (* the data of a component is asked of the page that is open; the server's answers are ours *)
  js {|globalThis.window = globalThis;
       globalThis.location = { pathname: "/dens/red", search: "?page=2" };
       globalThis.asked = [];
       globalThis.XMLHttpRequest = class {
         open(_, address) { asked.push(address); globalThis.request = this }
         send() {}
         getResponseHeader() { return this.kind }
         addEventListener(_, f) { this.arrived = f }
         answer(status, kind, text) { Object.assign(this, { status, kind, responseText: text }); this.arrived({}) } }|};
  Fur_csr.install_data ();
  let den = Fur.Data.local_client "a den" ~fallback:"…" in
  let shown_after answer = js ("request.answer" ^ answer); Fur.Data.value den in
  let after_a_page = shown_after {|(200, "text/html; charset=utf-8", "<html>sign in</html>")|} in
  let after_a_no = shown_after {|(404, "text/plain", "no such value")|} in
  let after_the_value = shown_after {|(200, "text/plain", "red")|} in
  js {|location.search = ""|};
  Fur.Data.refetch den;
  let asked = Fur_js.to_text (eval "asked.join()") in
  if [ after_a_page; after_a_no; after_the_value; asked ] <> [ "…"; "…"; "red"; "/dens/red?page=2&fur-data=a%20den,/dens/red?fur-data=a%20den" ]
  then (print_endline ("FAIL a page is not asked for its data: " ^ asked); exit 1);
  print_endline "  ok   the data of a component is asked of the page that is open, and a page is none";

  (* a page whose server refuses one of its two subscriptions; the socket and the console are ours *)
  js {|globalThis.location = { protocol: "http:", host: "den.test" };
       globalThis.requestAnimationFrame = run => run();
       globalThis.said = []; console.error = line => said.push(line);
       globalThis.WebSocket = class { constructor() { globalThis.socket = this } send() {} close() {} }|};
  let from_server frame = js (Printf.sprintf "socket.onmessage({ data: %S })" frame) in
  let named name = Pulse.Publication.define name ~params:Fennec_pulse_sift.Sift.a0 in
  let dens = Rows.subscribe (named "dens") () and foxes = Rows.subscribe (named "foxes") () in
  let page () = (Fur.peek dens, Fur.peek foxes, Fur.peek (Pulse.refused ())) in
  let shows what expected = if page () = expected then print_endline ("  ok   " ^ what) else (print_endline ("FAIL " ^ what); exit 1) in
  js "socket.onopen()";
  shows "nothing is ready before the server has answered" (false, false, []);
  from_server {|{"msg":"ready","subs":["s1"]}|};
  from_server {|{"msg":"nosub","id":"s2","error":{"error":"403","reason":"Members only"}}|};
  shows "a refused subscription is not ready, and says why" (true, false, [ ("foxes", ("403", "Members only")) ]);
  if Fur_js.to_text (eval "said.join()") <> {|fennec: the subscription to "foxes" is refused (403): Members only|} then
    (print_endline "FAIL the browser's console does not say it"; exit 1);
  from_server {|{"msg":"ready","subs":["s2"]}|};
  shows "until the server sends it after all, to somebody who has signed in" (true, true, []);

  (* what a page does by itself brings nothing along that only a hand-written query needs: that would be half a bundle more *)
  ignore (Fennec_accounts_client.of_ddp (Ddp_client.default ()), Fur.peek (Rows.total (named "dens") ()));
  let by_hand = Bson.doc [ ("$expr", Bson.bool true) ] in
  (match Query.Matcher.plain by_hand with
  | exception Burrow_core.Refused.Refused (code, _) when code = Query.Vocabulary.missing -> print_endline "  ok   a page has of the query language what its queries need"
  | _ -> print_endline "FAIL something of Fennec's client brings the whole query language into every page"; exit 1);
  ignore ((Ddp_client.find [@alert "-deprecated"]) (Ddp_client.default ()) "dens" ());
  ignore (Query.Matcher.plain by_hand);
  print_endline "  ok   and all of it for a query by hand";
  exit 0
