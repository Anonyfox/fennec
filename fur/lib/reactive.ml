(* Signals, and what runs again when one changes. A signal that the setup of a component makes belongs to that instance, one of a
   module to everybody: one primitive, and where it stands decides. *)

module Platform = Fur_platform

(* A reaction carries scheduler bookkeeping beyond its [run]/[deps]:
   - [dirty]: already enqueued for the next flush (dedup — a diamond marks it once);
   - [alive]: cleared by [dispose] so a queued-then-disposed reaction is skipped, not run;
   - [epoch]/[runs]: a per-flush execution counter that bounds re-entrancy — a self-writing
     effect re-marks itself but can only re-run [reentry_cap] times within one flush, so it
     terminates instead of stack-overflowing or spinning forever. *)
type reaction =
  { run : unit -> unit; mutable deps : psig list;
    mutable dirty : bool; mutable alive : bool; mutable epoch : int; mutable runs : int }
(* [subs] is atomic: a module-level signal is read by renders on every domain of the server at once,
   and a plain [mutable] list would lose or resurrect subscribers under that race (a resurrected,
   disposed reaction is a leak). Under js_of_ocaml an [Atomic.t] is a plain field — no browser tax. *)
and 'a signal = { mutable v : 'a; subs : reaction list Atomic.t; eq : 'a -> 'a -> bool }
and psig = P : 'a signal -> psig

(* The reactive runtime's mutable state — the running reaction, the flush queue and its flags, the
   cleanup scope, the mount queue — lives PER DOMAIN. The browser has one domain, so it is the old
   single global; the native server renders on every core at once, and a process-wide [current] /
   [pending] let one domain's render subscribe to another's reaction and corrupt a shared Queue.
   [Domain.DLS.get] is one array read, and each entry point fetches the record once. *)
type rt = {
  current : reaction option ref;
  pending : reaction Queue.t;
  batch_depth : int ref;
  flush_scheduled : bool ref;   (* a microtask flush is already queued (browser) *)
  flushing : bool ref;          (* re-entrancy guard: a flush is in progress *)
  flush_epoch : int ref;
  current_cleanups : (unit -> unit) list ref ref;
  root_cleanups : (unit -> unit) list ref;  (* the scope outside any mounted instance *)
  mount_queue : ((unit -> unit) list ref * (unit -> unit)) list ref;
}
let rt_key =
  Domain.DLS.new_key (fun () ->
      let root = ref [] in
      { current = ref None; pending = Queue.create (); batch_depth = ref 0; flush_scheduled = ref false;
        flushing = ref false; flush_epoch = ref 0; current_cleanups = ref root; root_cleanups = root; mount_queue = ref [] })
let rt () = Domain.DLS.get rt_key
let mk_reaction run = { run; deps = []; dirty = false; alive = true; epoch = 0; runs = 0 }

(* platform flag: the client entrypoint flips this true; native SSR leaves it false. Defined
   here (above the scheduler) because the flush-timing decision reads it. *)
let is_browser = ref false

(* [eq] decides whether a [set] is a real change (and thus notifies). Defaults to structural equality —
   and, for a value structural equality can't compare (one holding a closure, a JS object: [=] raises),
   to physical equality, so a signal or memo of such a value is simply "changed when it is a new one"
   instead of an uncaught [compare: functional value] that takes the page down. Pass
   ~eq:(fun _ _ -> false) to always notify, or a custom one. *)
let same a b = try a = b with Invalid_argument _ -> a == b
let signal ?(eq = same) v = { v; subs = Atomic.make []; eq }
let rec subscribe s e =
  let l = Atomic.get s.subs in
  if not (List.memq e l) then
    if Atomic.compare_and_set s.subs l (e :: l) then e.deps <- P s :: e.deps else subscribe s e
let rec unsubscribe s e =
  let l = Atomic.get s.subs in
  if List.memq e l && not (Atomic.compare_and_set s.subs l (List.filter (fun e' -> e' != e) l)) then unsubscribe s e
let peek s = s.v
let get s =
  (match !((rt ()).current) with
   | Some e -> subscribe s e
   | None -> ());
  s.v
let run_effect e =
  List.iter (fun (P s) -> unsubscribe s e) e.deps;
  e.deps <- [];
  let current = (rt ()).current in
  let prev = !current in current := Some e;
  Fun.protect ~finally:(fun () -> current := prev) e.run

(* ──── batched effect scheduler ────
   A [set] writes the value SYNCHRONOUSLY (so [get] right after [set] sees the new value), then
   marks each subscriber dirty into a dedup'd FIFO and requests ONE flush — it never re-runs an
   effect inline. So N writes in one turn collapse to a single render pass, and a diamond (two
   signals feeding one effect) re-runs that effect once.

   FLUSH TIMING: inside an open [batch]/[flush_sync] the flush is deferred to the outermost close.
   Otherwise, on the browser it is a microtask (one per turn, via [Platform.schedule]) so a whole
   event handler's writes coalesce; on native (SSR / tests) it runs immediately — keeping the
   long-standing synchronous-after-[set] behavior the unit tests and the one-shot SSR render rely
   on. [Platform.schedule] is itself synchronous on native, so even a test that flips [is_browser]
   stays deterministic. *)
let reentry_cap = 100             (* max re-runs of one reaction within a single flush *)

let mark e =
  if e.alive && not e.dirty then (e.dirty <- true; Queue.add e (rt ()).pending)

(* runs the [on_mount]s that components mounted during this flush queued (set below, once
   [flush_mounts] exists); true if it ran any — their writes may have dirtied more reactions *)
let run_queued_mounts : (unit -> bool) ref = ref (fun () -> false)

let flush () =
  let { flushing; flush_epoch; flush_scheduled; pending; _ } = rt () in
  if not !flushing then begin
    flushing := true;
    incr flush_epoch;
    let ep = !flush_epoch in
    Fun.protect ~finally:(fun () -> flushing := false; flush_scheduled := false) (fun () ->
      let rec drain () =
        while not (Queue.is_empty pending) do
          let e = Queue.pop pending in
          e.dirty <- false;
          if e.alive then begin
            if e.epoch <> ep then (e.epoch <- ep; e.runs <- 0);
            e.runs <- e.runs + 1;
            (* a self-writing effect re-marks itself; stop re-running it past the cap so the
               flush terminates (bounded), rather than spinning or overflowing the stack *)
            if e.runs <= reentry_cap then run_effect e
          end
        done;
        (* the DOM is patched: components this pass mounted get their on_mount now (and what those
           write is drained in the same flush) *)
        if !run_queued_mounts () then drain ()
      in
      drain ())
  end

let request_flush () =
  let { batch_depth; flush_scheduled; _ } = rt () in
  if !batch_depth > 0 then ()                 (* deferred to the batch close *)
  else if !is_browser then
    (if not !flush_scheduled then (flush_scheduled := true; Platform.schedule flush))
  else flush ()                               (* native: synchronous *)

let set s v = if not (s.eq v s.v) then (s.v <- v; List.iter mark (Atomic.get s.subs); request_flush ())
let update s f = set s (f (peek s))

(* Run [f] with writes batched: every [set] inside defers its flush to the outermost close,
   so a transaction of N writes renders once. The flush at close is SYNCHRONOUS (React
   flushSync-style) — when [f] returns, every dependent effect has already re-run and the DOM
   reflects the final state. Nestable (depth-counted). [batch] is the alias for grouping
   without the synchronous-flush emphasis; both share one body. *)
let flush_sync f =
  let batch_depth = (rt ()).batch_depth in
  incr batch_depth;
  Fun.protect ~finally:(fun () -> decr batch_depth; if !batch_depth = 0 then flush ()) f
let batch f = flush_sync f

let dispose e =  (* unmount: unsubscribe from everything so it never re-runs *)
  e.alive <- false; e.dirty <- false;
  List.iter (fun (P s) -> unsubscribe s e) e.deps;
  e.deps <- []

(* Effect scope: cleanups registered during a component's setup/first render are
   tied to THAT instance and run on its unmount. The DOM runtime points
   [current_cleanups] at the mounting instance's accumulator (save/restore per
   instance, so nested children scope correctly). Used by Head.use to remove its
   head contribution on unmount, by subscriptions, etc. A no-op container on the
   server (SSR never unmounts). *)
(* On the server nothing unmounts, so a cleanup registered outside any mounted instance (every one an
   SSR render registers: a [watch]/[memo] disposer, a [Head.use] removal, a timer's cancel) used to pile
   up in the root scope for the life of the process — with everything its closure holds, and its
   reaction still subscribed to whatever long-lived signal it read. ~28 KB per request on Cosmolytic,
   1.6 GB in 8 s of one page. So the server files it in the RENDER's scope — fiber-local, like the
   request's seed table — which {!Data.with_context} runs once the page (head included) is
   serialized. A render outside any context (a one-shot [to_html]) keeps the old root scope. *)
let render_scope_slot = "fur:render-scope"
let on_cleanup f =
  let { current_cleanups; root_cleanups; _ } = rt () in
  let r = !current_cleanups in
  if r == root_cleanups && not !is_browser then
    match Platform.slot_get render_scope_slot with
    | Some scope -> let scope : (unit -> unit) list ref = Obj.obj scope in scope := f :: !scope
    | None -> r := f :: !r
  else r := f :: !r

(* on_mount: a browser-only side effect (à la Vue's onMounted / React useEffect[]).
   Registered during setup, run once AFTER the initial client render adopts the SSR
   DOM. A no-op on the server, so SSR never executes browser-only handlers.

   OWNER SCOPE: each queued callback captures the cleanups ref of the component that
   registered it (= [!current_cleanups] at registration, which [instantiate] has
   pointed at the owning instance). [flush_mounts] rebinds [current_cleanups] to that
   ref while running the callback, so a [watch]/subscription started inside on_mount —
   the documented place to subscribe — registers its disposer on the OWNING component
   and is torn down on its unmount. Without the pairing the disposer would land on
   whatever scope happened to be current at flush time (the root) and leak for the
   page's life; over list/row churn that is unbounded. *)
let on_mount f =
  if !is_browser then (let { mount_queue; current_cleanups; _ } = rt () in mount_queue := (!current_cleanups, f) :: !mount_queue)
(* AFTER BOOT, EVERY MOUNT: the boot (hydration, a navigation) calls [flush_mounts] itself, once the
   page's DOM is adopted. From then on a component can also mount through a plain re-render — the
   signed-in view replacing a sign-in form — and its on_mount must run then, like React's
   useEffect/Vue's onMounted, not at some later navigation. So the first explicit flush arms the
   scheduler, which then runs queued mounts at the end of each flush, once the DOM is patched. Before
   boot nothing changes: hydration's mounts still wait for the explicit call. *)
let mounts_armed = ref false
let flush_mounts () =
  mounts_armed := true;
  let { mount_queue; current_cleanups; _ } = rt () in
  let q = List.rev !mount_queue in
  mount_queue := [];
  let saved = !current_cleanups in
  List.iter (fun (owner, f) ->
      current_cleanups := owner;
      Fun.protect ~finally:(fun () -> current_cleanups := saved) f)
    q
let () = run_queued_mounts := fun () -> !mounts_armed && !((rt ()).mount_queue) <> [] && (flush_mounts (); true)

(* reactive side-effect (à la Solid createEffect / MobX autorun): runs now, re-runs
   when a signal it read changes, auto-disposed on the owning component's unmount.
   Returns a stop handle. (Named [watch] because [effect] is an OCaml 5 keyword.) *)
let watch f =
  let e = mk_reaction f in
  run_effect e;
  on_cleanup (fun () -> dispose e);
  fun () -> dispose e

(* ──── memo: a cached, derived signal ────
   A memo is a plain {!signal} whose value tracks a pure computation [f] over other signals.
   Because it returns a [signal], reads go through the ordinary {!get}/{!peek} — there is no
   custom getter — so the value must already be fresh when read; the memo refreshes eagerly within
   the effect flush, but each refresh costs at most one [f] per flush.

   One internal tracker reaction runs [f] under dependency tracking and pushes the result into the
   value signal [out] with the [eq] short-circuit (so downstream readers re-run only on a real
   change). A dependency change enqueues the tracker; the flush runs it ONCE — deduped by the
   reaction's dirty bit, so a diamond of deps recomputes [f] once — and BEFORE any dependent reader
   that was enqueued after it (glitch-free). Reading the memo many times between changes is free: a
   bare [get out], no recomputation. The tracker is seeded once at construction and, like {!watch},
   auto-disposed on the owning component's unmount. *)
let memo (type a) ?(eq = (same : a -> a -> bool)) (f : unit -> a) : a signal =
  let out : a signal = { v = Obj.magic (); subs = Atomic.make []; eq } in
  let seeded = ref false in
  let tracker =
    mk_reaction (fun () ->
        let v = f () in
        (* first computation writes [out] directly (no spurious notify, no eq on the junk seed);
           later recomputes go through [set] so observers are marked + the eq guard applies *)
        if not !seeded then (out.v <- v; seeded := true) else set out v)
  in
  run_effect tracker;                          (* seed: compute now, track deps from the start *)
  on_cleanup (fun () -> dispose tracker);
  out

(* int-signal arithmetic sugar: count += 1 / count -= 1 *)
let ( += ) s n = update s (fun x -> x + n)
let ( -= ) s n = update s (fun x -> x - n)
