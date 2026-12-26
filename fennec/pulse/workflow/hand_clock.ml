(* A clock for tests that is set by hand, and wakes those who wait for a moment that has come. Nothing of it is in a release. *)

module%fixture By_hand = struct
  type t = { mutable now : float; moved : Eio.Condition.t }
  type time = float

  let now t = t.now
  let rec sleep_until t moment = if t.now < moment then (Eio.Condition.await_no_mutex t.moved; sleep_until t moment)
end

let%fixture make now = { By_hand.now; moved = Eio.Condition.create () }
let%fixture clock t : float Eio.Time.clock_ty Eio.Resource.t = Eio.Resource.T (t, Eio.Time.Pi.clock (module By_hand))

(* whoever can go on goes as far as they get *)
let%fixture settle () = for _ = 1 to 20 do Eio.Fiber.yield () done

let%fixture later (t : By_hand.t) seconds = t.now <- t.now +. seconds; Eio.Condition.broadcast t.moved
let%fixture after t seconds = later t seconds; settle ()

(* [f] in a server of its own, whose database is in memory and empty *)
let%fixture serving f =
  Hunt_unit.with_env [ ("MONGO_URL", ":memory:") ] @@ fun () ->
  Eio_main.run @@ fun _env ->
  Eio.Switch.run @@ fun sw ->
  Fennec_data.open_on sw;
  List.iter (fun name -> ignore (Fennec_data.remove (Fennec_data.collection ~name ()) (Bson.doc []))) (Fennec_data.collection_names ());
  f sw
