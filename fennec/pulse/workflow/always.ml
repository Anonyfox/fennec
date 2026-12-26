let known : (string * (unit -> unit)) list ref = ref []
let register ~name body = known := !known @ [ (name, body) ]
let names () = List.map fst !known
let reset () = known := []

(* One that has gone on for a while and falls begins again after a second. One that falls at once waits longer each time, so that neither the
   log nor a server elsewhere drowns. *)
let first_pause = 1.
let longest_pause = 60.

let rec again ~clock name body ~pause =
  let began = Eio.Time.now clock in
  (match body () with
  | () -> ()
  | exception (Eio.Cancel.Cancelled _ as e) -> raise e
  | exception e -> Printf.eprintf "fennec: %s, which always runs, fell and begins again: %s\n%!" name (match e with Failure why -> why | e -> Printexc.to_string e));
  let pause = if Eio.Time.now clock -. began > longest_pause then first_pause else pause in
  Eio.Time.sleep clock pause;
  again ~clock name body ~pause:(Float.min longest_pause (pause *. 2.))

let rec keep ~clock (name, body) =
  (match Lease.hold ~clock ("always " ^ name) (fun _still -> again ~clock name body ~pause:first_pause) with
  | () -> ()
  | exception (Eio.Cancel.Cancelled _ as e) -> raise e
  | exception Lease.Lost -> ()
  | exception e -> Printf.eprintf "fennec: %s cannot run: %s\n%!" name (Printexc.to_string e); Eio.Time.sleep clock longest_pause);
  keep ~clock (name, body)

let start ~sw ~clock =
  List.iter (fun one -> Eio.Fiber.fork_daemon ~sw (fun () -> Underway.until_the_end (fun () -> keep ~clock one); `Stop_daemon)) !known

let%fixture on_servers f =
  reset ();
  Underway.reset ();
  Hand_clock.serving @@ fun _sw ->
  let hand = Hand_clock.make 0. in
  let clock = Hand_clock.clock hand in
  let server during = Eio.Switch.run (fun sw -> start ~sw ~clock; during ()) in
  Fun.protect ~finally:(fun () -> reset (); Underway.reset ()) (fun () -> f ~server ~after:(fun seconds -> for _ = 1 to seconds do Hand_clock.after hand 1. done))

let%test_unit "one server has it, and when that one ends the other one does" =
  on_servers @@ fun ~server ~after ->
  let now = ref 0 and begun = ref 0 in
  register ~name:"follow" (fun () -> incr now; incr begun; Fun.protect Eio.Fiber.await_cancel ~finally:(fun () -> decr now));
  Eio.Fiber.first
    (fun () -> server Eio.Fiber.await_cancel)
    (fun () ->
      Eio.Fiber.first (fun () -> server Eio.Fiber.await_cancel) (fun () -> after 40; Hunt_unit.check "once" (!now = 1 && !begun = 1));
      after 40;
      Hunt_unit.check "again once" (!now = 1 && !begun <= 2));
  Hunt_unit.check "none is left" (!now = 0)

let%test_unit "it begins again when it falls, and more and more slowly if it falls at once" =
  on_servers @@ fun ~server ~after ->
  let begun = ref 0 in
  register ~name:"falls" (fun () -> incr begun; failwith "nobody there");
  server (fun () ->
      after 4;
      let soon = !begun in
      after 125;
      Hunt_unit.check_eq ~show:string_of_int "soon" ~expected:3 ~got:soon;
      Hunt_unit.check "in two minutes a few times" (!begun > 5 && !begun < 10))

let%test_unit "the end of the server is its end" =
  on_servers @@ fun ~server ~after ->
  let over = ref false in
  register ~name:"follow" (fun () -> Fun.protect Eio.Fiber.await_cancel ~finally:(fun () -> over := true));
  server (fun () -> after 1; Underway.begin_to_end (); after 1; Hunt_unit.check "over" !over)
