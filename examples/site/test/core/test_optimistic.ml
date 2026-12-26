(* [optimistic] of a method, natively. That of web/methods/add_task.ml says the same [Task.create] as [call] does. In the browser it is done to the
   rows that are there, within the method's own simulation, and not to a server. Here we stand in the place of the browser with a backend that
   records, and run it: it must call [create] once, inside the simulation of the call. *)

let check msg c = if c then Printf.printf "  ok: %s\n%!" msg else (Printf.printf "  FAIL: %s\n%!" msg; exit 1)

let creates = ref 0
let saw_sim = ref false

(* the recording client backend, installed where the browser would install its Sim-routing one *)
let () =
  Fennec_pulse_live_client.Coll_writer.install
    {
      Fennec_pulse_live_client.Coll_writer.create =
        (fun _def v ->
          incr creates;
          if Fennec_pulse_live_client.Coll_writer.current_sim () <> None then saw_sim := true;
          v);
      save = (fun _ v -> v);
      delete = (fun _ _ -> ());
      read = (fun _ _ -> []);
      count = (fun _ _ -> 0);
    }

let () =
  check "the method has it" (Fennec_pulse_method.Method.stub Add_task.declared <> None);
  let stub = Option.get (Fennec_pulse_method.Method.stub Add_task.declared) in
  let w = Fennec_pulse_live.Sim.writes (Fennec_pulse_live.Merge_store.create ()) ~sim:"sim1" ~seed:"seed1" in
  stub w ("Buy milk", ());
  check "its Task.create routed through Coll_writer (predicting the cache)" (!creates = 1);
  check "...inside the call's sim context (with_sim bound the ambient sim)" !saw_sim;

  (* Sim.save_t / remove_t — the typed surface one that saves or deletes uses, against a real merge
     store: insert -> save (full-doc update) -> delete, the cache reflecting each step. *)
  let open Fennec_pulse_live in
  let store = Merge_store.create () in
  let w = Sim.writes store ~sim:"sim_sd" ~seed:"seed_sd" in
  let count () = Array.length (Merge_store.fetch store (Fennec_pulse_sift.Def.name Task.collection) ()) in
  let id = (Sim.insert_t w Task.collection { Task.id = ""; title = "old"; body = "" }).id in
  check "insert_t put one row in the cache" (count () = 1);
  ignore (Sim.save_t w Task.collection { Task.id; title = "new"; body = "" });
  check "save_t kept the row (a full-doc update, not a remove)" (count () = 1);
  Sim.remove_t w Task.collection { Task.id; title = "new"; body = "" };
  check "remove_t tombstoned the row" (count () = 0);

  Printf.printf "all tests of optimistic passed\n%!"
