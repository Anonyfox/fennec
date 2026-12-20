(* Pulse.Outbox — the typed effect over the transactional outbox: a value sent is the value delivered
   (through the codec, with the intent id), a kind is defined once, and a stored payload the codec no
   longer reads is a delivery failure — retried, never handed to the deliverer half-read. *)

let () = Unix.putenv "MONGO_URL" ":memory:"

module Pulse = Fennec_pulse_app
module D = Fennec_mongo_dynamic.Dynamic
module Raw = Fennec_pulse_workflow.Outbox

let check msg c = if c then Printf.printf "  ok: %s\n%!" msg else (Printf.printf "  FAIL: %s\n%!" msg; exit 1)

module Click = struct
  type t = { slug : string; hops : int; tags : string list } [@@deriving model]
end

let () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  ignore env;
  D.set_switch sw;
  let got = ref [] in
  let click = Pulse.Outbox.define "click" Click.codec (fun ~id c -> got := (id, c) :: !got) in
  let tick () = Raw.tick (D.collection ~name:Raw.coll_name ()) ~now:1000 in
  Pulse.Outbox.send click { Click.slug = "dune"; hops = 3; tags = [ "a"; "b" ] };
  tick ();
  (match !got with
  | [ (id, c) ] ->
    check "the value sent is the value delivered" (c = { Click.slug = "dune"; hops = 3; tags = [ "a"; "b" ] });
    check "with the intent's id (the idempotency key)" (id <> "")
  | _ -> check "exactly one delivery" false);
  check "a kind is defined once"
    (match Pulse.Outbox.define "click" Click.codec (fun ~id:_ _ -> ()) with _ -> false | exception Invalid_argument _ -> true);
  got := [];
  Raw.enqueue ~kind:"click" ~payload:(Bson.doc [ ("slug", Bson.int 7) ]);
  tick ();
  check "a payload the codec can't read never reaches the deliverer" (!got = []);
  check "it stays owed (retried, then dead-lettered at the poison cap)"
    (D.count (D.collection ~name:Raw.coll_name ()) (Bson.doc []) = 1);
  print_endline "Pulse.Outbox: all checks passed"
