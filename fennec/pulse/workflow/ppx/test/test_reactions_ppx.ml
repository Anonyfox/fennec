(* The reactions ppx, behaviourally: a [@workflow] function is called like a NORMAL function (no
   W.make / W.call), [@after]/[@before] attach as typed reactions (the after fires post-commit with the
   result; the before vetoes), and [@cron]/[@every] register scheduled jobs. The compile-time
   circuit-breaker (a cyclic chain is a build error) is verified by a negative build, not here. *)

module S = Fennec_pulse_workflow.Schedule

let check msg c = if c then Printf.printf "  ok: %s\n%!" msg else (Printf.printf "  FAIL: %s\n%!" msg; exit 1)
let log = ref []

(* a workflow is just a function. The transaction + reactions are transparent. *)
let[@workflow] place name = String.uppercase_ascii name
let[@after place] receipt (name : string) = log := ("receipt:" ^ name) :: !log
let[@before place] guard (name : string) = if name = "" then failwith "empty name"

(* several parameters, curried like any function — and a guard in the SAME shape *)
let[@workflow] transfer (from : string) (to_ : string) (amount : int) = Printf.sprintf "%s->%s:%d" from to_ amount
let[@before transfer] positive _from _to amount = if amount <= 0 then failwith "amount must be positive"

(* one tuple parameter: the guard destructures the same tuple *)
let[@workflow] pair ((a : int), (b : int)) = a + b
let[@before pair] distinct (a, b) = if a = b then failwith "same"

(* a labelled parameter keeps its label in the guard *)
let[@workflow] greet ~(name : string) (times : int) = String.concat " " (List.init times (fun _ -> name))
let[@before greet] named ~name _times = if name = "" then failwith "nameless"

(* @cron / @every type-force a unit -> unit job *)
let[@cron "*/5 * * * *"] cleanup () = ()
let[@every 60.] heartbeat () = ()
let[@always] follow () = ()

let () =
  let r = place "ada" in
  (* called exactly like a normal function — the result is the body's result *)
  check "[@workflow] is called like a plain function" (r = "ADA");
  check "@after desugared and fired with the RESULT (not the input)" (!log = [ "receipt:ADA" ]);
  (try ignore (place "") with Failure _ -> ());
  check "@before guard vetoed (suppressed the after)" (!log = [ "receipt:ADA" ]);
  check "@cron + @every registered two scheduled jobs, by file and name" (List.mem "test_reactions_ppx.heartbeat" (S.job_names ()) && List.length (S.job_names ()) = 2);
  check "@always registered what always runs" (Fennec_pulse_workflow.Always.names () = [ "test_reactions_ppx.follow" ]);
  let refused f = match f () with _ -> false | exception Failure _ -> true in
  check "a curried workflow is called like a curried function" (transfer "a" "b" 3 = "a->b:3");
  check "its guard sees every parameter (the third vetoes)" (refused (fun () -> transfer "a" "b" 0));
  check "a tuple workflow's guard destructures the same tuple" (pair (1, 2) = 3 && refused (fun () -> pair (2, 2)));
  check "a ~labelled parameter reaches the guard by its label"
    (greet ~name:"yo" 2 = "yo yo" && refused (fun () -> greet ~name:"" 1));
  Printf.printf "all reactions-ppx tests passed\n%!"
