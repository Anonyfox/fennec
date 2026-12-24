(* For tests, and only there: a server on this machine that does with each connection what a test wants it to, for as long as [use] of
   its port lasts. *)

let%fixture run serves use =
  Eio_main.run @@ fun env ->
  let net = Eio.Stdenv.net env in
  Eio.Switch.run @@ fun sw ->
  let socket = Eio.Net.listen net ~sw ~reuse_addr:true ~backlog:5 (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0)) in
  let port = match Eio.Net.listening_addr socket with `Tcp (_, port) -> port | `Unix _ -> assert false in
  Eio.Fiber.first (fun () -> use ~net ~port) (fun () -> Eio.Net.run_server socket ~on_error:ignore (fun flow _ -> serves flow))
