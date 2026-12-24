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
  refused "the fetcher of a Data.local" ~saying:"fennec: the server's fetcher of /weather is in the browser's bundle" (fun () ->
      ignore (Fur.Data.local "weather" ~path:"/weather" ~fallback:"" (Fur.Data.Server_only.fn (fun () -> "sun"))));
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

  (* a page whose server refuses one of its two subscriptions; the socket and the console are ours *)
  let js source = ignore (Js_of_ocaml.Js.Unsafe.eval_string source) in
  js {|globalThis.window = globalThis;
       globalThis.location = { protocol: "http:", host: "den.test" };
       globalThis.requestAnimationFrame = run => run();
       globalThis.said = []; console.error = line => said.push(line);
       globalThis.WebSocket = class { constructor() { globalThis.socket = this } send() {} close() {} }|};
  let from_server frame = js (Printf.sprintf "socket.onmessage({ data: %S })" frame) in
  let dens = Pulse.subscribe ~name:"dens" () and foxes = Pulse.subscribe ~name:"foxes" () in
  let page () = (Fur.peek dens, Fur.peek foxes, Fur.peek (Pulse.refused ())) in
  let shows what expected = if page () = expected then print_endline ("  ok   " ^ what) else (print_endline ("FAIL " ^ what); exit 1) in
  js "socket.onopen()";
  shows "nothing is ready before the server has answered" (false, false, []);
  from_server {|{"msg":"ready","subs":["s1"]}|};
  from_server {|{"msg":"nosub","id":"s2","error":{"error":"403","reason":"Members only"}}|};
  shows "a refused subscription is not ready, and says why" (true, false, [ ("foxes", ("403", "Members only")) ]);
  if Js_of_ocaml.Js.(to_string (Unsafe.eval_string "said.join()")) <> {|fennec: the subscription to "foxes" is refused (403): Members only|} then
    (print_endline "FAIL the browser's console does not say it"; exit 1);
  from_server {|{"msg":"ready","subs":["s2"]}|};
  shows "until the server sends it after all, to somebody who has signed in" (true, true, []);
  exit 0
