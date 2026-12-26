(* Whole-library linking: maintenance.ml is a PURE [@every] that NOTHING in the app calls, and this test
   references no workflow module at all — yet the job registers, because the server's code is
   linked whole. We check the Schedule registry (registration, not execution). *)

module Schedule = Fennec.Pulse.Schedule

open Fennec_testing

let () =
  let names = Schedule.job_names () in
  check "the whole-linked library registered the pure @every nothing calls (maintenance.sweep_closed)"
    (List.mem "maintenance.sweep_closed" names);
  check "and the @cron in the ticket module too (tickets.auto_close_stale)"
    (List.mem "tickets.auto_close_stale" names);
  Printf.printf "all wiring tests passed\n%!"
