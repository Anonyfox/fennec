type t = { mutable now : int; less : Eio.Condition.t; ending : unit Eio.Promise.t; tell : unit Eio.Promise.u }

let fresh () = let ending, tell = Eio.Promise.create () in { now = 0; less = Eio.Condition.create (); ending; tell }
let all = ref (fresh ())
let reset () = all := fresh ()

let during f =
  let t = !all in
  t.now <- t.now + 1;
  Fun.protect f ~finally:(fun () -> t.now <- t.now - 1; Eio.Condition.broadcast t.less)

let is_ending () = Eio.Promise.is_resolved !all.ending
let until_the_end f = let t = !all in Eio.Fiber.first f (fun () -> Eio.Promise.await t.ending)
let begin_to_end () = ignore (Eio.Promise.try_resolve !all.tell ())

let finish ~clock ~within =
  let t = !all in
  let rec quiet () = if t.now > 0 then (Eio.Condition.await_no_mutex t.less; quiet ()) in
  Eio.Fiber.first quiet (fun () -> Eio.Time.sleep clock within)

let%test_unit "what is underway has its time, what has no end is over at once" =
  Hand_clock.serving @@ fun sw ->
  reset ();
  let hand = Hand_clock.make 0. in
  let clock = Hand_clock.clock hand and said = ref [] in
  let say what = said := what :: !said in
  let fork f = Eio.Fiber.fork ~sw f in
  fork (fun () -> during (fun () -> Eio.Time.sleep clock 3.; say "a job is done"));
  fork (fun () -> until_the_end (fun () -> try Eio.Fiber.await_cancel () with e -> say "the endless one is over"; raise e));
  Hand_clock.settle ();
  begin_to_end ();
  Hand_clock.settle ();
  fork (fun () -> finish ~clock ~within:8.; say "the end");
  List.iter (Hand_clock.after hand) [ 1.; 1.; 1. ];
  fork (fun () -> during (fun () -> Eio.Time.sleep clock 60.));
  fork (fun () -> finish ~clock ~within:8.; say "not longer");
  Hand_clock.after hand 8.;
  Hunt_unit.check_eq ~show:(String.concat ", ") "in this order" ~expected:[ "the endless one is over"; "a job is done"; "the end"; "not longer" ] ~got:(List.rev !said);
  reset ();
  Hand_clock.after hand 60.
