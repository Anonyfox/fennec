(* A test of an app's migration: old documents are stored, it runs, and they are as the type is now. *)

module Migration = Fennec_pulse_workflow.Migration
open Fennec_testing

let in_cents row =
  match Bson.get row "euros" with
  | Some (Int euros) -> Migration.[ set [ ("price", Bson.int (euros * 100)) ]; unset [ "euros" ] ]
  | Some _ -> failwith "euros is no number"
  | None -> []

let () =
  Migration.register ~date:"2026-12-26" ~file:"migrations/prices_in_cents.ml" ~written:"" ~how:At_start ~compatible:false (fun () -> Migration.each "products" in_cents);
  let stove euros = Bson.(doc [ ("_id", str "stove"); ("euros", euros) ]) in
  check "outside of a run it says so" (match migrate "prices_in_cents" with () -> false | exception Failure why -> contains why "inside of Fennec_testing.run");
  run ~db:":memory:" @@ fun () ->
  check "a service of the test finds the network and the clock" (match Fennec_host.Surroundings.(net (), clock ()) with _ -> true | exception Failure _ -> false);
  store "products" [ stove (Bson.int 129) ];
  migrate "prices_in_cents";
  check "one that has run at the start runs again over what the test has stored" (stored "products" = [ Bson.(doc [ ("_id", str "stove"); ("price", int 12_900) ]) ]);
  migrate "prices_in_cents";
  check "what is new already stays" (stored "products" = [ Bson.(doc [ ("_id", str "stove"); ("price", int 12_900) ]) ]);
  store "products" [ Bson.(doc [ ("_id", str "lamp"); ("euros", str "nine") ]) ];
  check "one that fails raises, and names the row" (match migrate "prices_in_cents" with () -> false | exception Failure why -> contains why "lamp" && contains why "euros is no number");
  check "a name that is wrong is told" (match migrate "prices_in_cent" with () -> false | exception Failure why -> contains why "no migration prices_in_cent")
