open Fur

let%test "peek initial" =
  let s = signal 0 in
  peek s = 0

let%test_unit "effect runs once on create" =
  let s = signal 0 in
  let runs = ref 0 in
  let (_ : unit -> unit) = watch (fun () -> incr runs; ignore (get s)) in
  Hunt_unit.check "effect runs once on create" (!runs = 1)

let%test_unit "effect re-runs on change" =
  let s = signal 0 in
  let runs = ref 0 in
  let (_ : unit -> unit) = watch (fun () -> incr runs; ignore (get s)) in
  set s 1;
  Hunt_unit.check "effect re-runs on change" (!runs = 2)

let%test_unit "no re-run on equal set" =
  let s = signal 0 in
  let runs = ref 0 in
  let (_ : unit -> unit) = watch (fun () -> incr runs; ignore (get s)) in
  set s 1; set s 1;
  Hunt_unit.check "no re-run on equal set" (!runs = 2)

let%test_unit "update notifies" =
  let s = signal 0 in
  let runs = ref 0 in
  let (_ : unit -> unit) = watch (fun () -> incr runs; ignore (get s)) in
  set s 1; update s (fun n -> n + 1);
  Hunt_unit.check "update notifies" (!runs = 3 && peek s = 2)

let%test_unit "disposed effect never re-runs" =
  let s = signal 0 in
  let r2 = ref 0 in
  let stop = watch (fun () -> incr r2; ignore (get s)) in
  let before = !r2 in
  stop (); set s 99;
  Hunt_unit.check "disposed effect never re-runs" (!r2 = before)

let%test_unit "dynamic deps: tracks a" =
  let a = signal 1 and b = signal 10 and pick = signal true in
  let last = ref 0 in
  let (_ : unit -> unit) = watch (fun () -> last := if get pick then get a else get b) in
  Hunt_unit.check "dynamic deps: tracks a" (!last = 1)

let%test_unit "switches to b" =
  let a = signal 1 and b = signal 10 and pick = signal true in
  let last = ref 0 in
  let (_ : unit -> unit) = watch (fun () -> last := if get pick then get a else get b) in
  set pick false;
  Hunt_unit.check "switches to b" (!last = 10)

let%test_unit "no longer tracks a after switch" =
  let a = signal 1 and b = signal 10 and pick = signal true in
  let last = ref 0 in
  let (_ : unit -> unit) = watch (fun () -> last := if get pick then get a else get b) in
  set pick false; set a 5;
  Hunt_unit.check "no longer tracks a after switch" (!last = 10)

let%test "a memo of a closure is fine: a new one is a change, the same one is not — never a crash" =
  let n = signal 1 in
  let runs = ref 0 in
  let lookup = memo (fun () -> let k = get n in fun x -> x + k) in
  let (_ : unit -> unit) = watch (fun () -> incr runs; ignore ((get lookup) 0)) in
  set n 2;
  let after_change = !runs in
  set lookup (peek lookup);
  get lookup 1 = 3 && after_change = 2 && !runs = 2

let%test_unit "custom eq (always-notify) re-runs on equal set" =
  let no = signal 0 ~eq:(fun _ _ -> false) in
  let c = ref 0 in
  let (_ : unit -> unit) = watch (fun () -> incr c; ignore (get no)) in
  set no 0;
  Hunt_unit.check "custom eq (always-notify) re-runs on equal set" (!c = 2)

(* the value write is synchronous even though the effect flush is batched: [get]/[peek] right
   after [set] must observe the new value (only the re-render is deferred). *)
let%test "get right after set sees the new value (write is synchronous)" =
  let s = signal 0 in
  set s 7;
  peek s = 7 && (let seen = ref (-1) in flush_sync (fun () -> set s 9; seen := peek s); !seen = 9)

(* re-entrancy guard: an effect that SETs a signal it GETs must terminate (bounded), not recurse
   into a stack overflow or spin forever. After it settles, the signal advanced by the cap and the
   effect ran a bounded number of times. *)
let%test "self-writing effect terminates (bounded, no overflow)" =
  let c = signal 0 in
  let runs = ref 0 in
  let (_ : unit -> unit) = watch (fun () -> incr runs; let v = get c in if v < 1_000_000 then set c (v + 1)) in
  (* it must have stopped on its own; the cap bounds both the run count and the value *)
  !runs <= reentry_cap + 1 && peek c <= reentry_cap + 1 && peek c > 0

(* flush_sync forces a synchronous flush: after it returns, a pending re-render has ALREADY run,
   even though a bare batched write would otherwise defer. Here the effect's side effect (a ref)
   is observable immediately after flush_sync, with no extra flush. *)
let%test "flush_sync forces a synchronous flush" =
  let s = signal 0 in
  let mirror = ref 0 in
  let (_ : unit -> unit) = watch (fun () -> mirror := get s) in
  flush_sync (fun () -> set s 42);
  !mirror = 42

(* a memo caches between reads (f runs at most once per change) and recomputes once per batch even
   when several deps change together; downstream observers see the fresh value. *)
let%test "memo caches between reads and recomputes once per batch" =
  let a = signal 2 and b = signal 3 in
  let calls = ref 0 in
  let m = memo (fun () -> incr calls; get a + get b) in
  let seed_calls = !calls in                       (* 1: seeded at construction *)
  let r1 = peek m and r2 = peek m and r3 = peek m in
  let cached = !calls in                           (* still seed_calls — reads don't recompute *)
  flush_sync (fun () -> set a 10; set b 20);        (* two deps in one batch → ONE recompute *)
  let after_batch_calls = !calls in
  seed_calls = 1 && r1 = 5 && r2 = 5 && r3 = 5 && cached = 1
  && peek m = 30 && after_batch_calls = 2

(* a memo is glitch-free with batching: an effect that reads the memo sees the post-batch value
   once, not an intermediate value per dep write. *)
let%test "memo is glitch-free: observer sees one consistent update per batch" =
  let a = signal 1 and b = signal 1 in
  let m = memo (fun () -> get a + get b) in
  let observed = ref [] in
  let (_ : unit -> unit) = watch (fun () -> observed := get m :: !observed) in   (* initial run records 2 *)
  flush_sync (fun () -> set a 5; set b 5);                       (* one update to 10 *)
  (* the observer ran once at creation (2) and once for the batched memo change (10) — never on a
     half-applied intermediate like 6 *)
  !observed = [ 10; 2 ]
