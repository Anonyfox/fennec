(* For tests of what takes minutes, and only there: a clock that goes on to the next moment for which somebody waits, as soon as nothing
   else happens. *)

let%fixture run test =
  Eio_mock.Backend.run_full @@ fun env ->
  (* it tells of each step otherwise *)
  let silent = { Eio.Debug.traceln = (fun ?__POS__:_ words -> Format.ikfprintf ignore Format.err_formatter words) } in
  Eio.Fiber.with_binding env#debug#traceln silent @@ fun () ->
  let clock = Eio_mock.Clock.Mono.make () in
  let rec go_on () =
    for _ = 1 to 50 do Eio.Fiber.yield () done;
    if not (Eio_mock.Clock.Mono.try_advance clock) then failwith "nothing will ever happen here";
    go_on ()
  in
  let now () = Int64.to_float (Mtime.to_uint64_ns (Eio.Time.Mono.now clock)) /. 1e9 in
  Eio.Fiber.first (fun () -> test ~timeout:(Eio.Time.Timeout.seconds clock) ~sleep:(Eio.Time.Mono.sleep clock) ~now) go_on
