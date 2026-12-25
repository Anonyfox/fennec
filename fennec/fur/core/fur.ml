(* Fur — platform-agnostic core: signals + vnode + SSR. The state model is uniform:
   a signal in a component's setup is LOCAL (per-instance); a signal in a shared
   module is GLOBAL. get subscribes, set/update notify. One primitive, scoped by
   where you define it. *)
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
  mutable paper : Buffer.t option;  (* what the last page was written into, for the next one *)
}
let rt_key =
  Domain.DLS.new_key (fun () ->
      let root = ref [] in
      { current = ref None; pending = Queue.create (); batch_depth = ref 0; flush_scheduled = ref false;
        flushing = ref false; flush_epoch = ref 0; current_cleanups = ref root; root_cleanups = root; mount_queue = ref []; paper = None })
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

(* IMPORTANT — per-request isolation (the concurrency seam).
   Several pieces below keep PER-RENDER state in MODULE GLOBALS: Head.sources, the
   Data.seed table + Data.source hook, and each Router's `current` signal. On the
   client that's correct (one document, one app, single-threaded). In the one-shot
   SSR binary it's also fine (one render per process). But fennec's REAL server is
   concurrent (Eio fibers), and these globals would race/bleed across simultaneous
   requests. Before this meets the real server, give each request its own context —
   the clean fix is Eio fiber-local storage (Eio.Fiber.with_binding / a per-request
   record threaded by the handler), NOT locks. This changes no public API: resource/
   Head.use/Router stay identical; only WHERE their backing store lives changes.
   Every such global below is tagged `IMPORTANT: per-request state`. *)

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

let every secs f = on_cleanup (Platform.set_interval secs f)
let after secs f = let (_cancel : unit -> unit) = Platform.set_timeout secs f in ()
let on_scroll f = on_cleanup (Platform.on_frame_scroll f)

(* a shortcut is a bare key pressed outside a field; Escape always counts, so a field can be left *)
let on_key f =
  on_cleanup
    (Platform.on_keydown (fun () ->
         let k = Platform.event_key () in
         if k = "Escape" || not (Platform.event_in_field () || Platform.event_chord ()) then f k))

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

(* ---- ambient current event ----
   Handlers stay [unit -> unit]; these accessors read the event being dispatched via
   the linked Platform (browser reads the live js_of_ocaml event; native returns safe
   defaults). During SSR no handler runs, so event code can't touch the server render. *)
let target_value = Platform.event_value      (* an input/textarea/select's current value *)
let target_checked = Platform.event_checked  (* a checkbox/radio's checked state *)
let key = Platform.event_key                  (* a keyboard event's key, e.g. "Enter" *)
let chord = Platform.event_chord               (* Ctrl, Cmd or Alt held during the current event *)
let prevent_default = Platform.event_prevent_default
let target_number = Platform.event_number    (* a numeric target property: scrollTop, selectionStart, … *)
let set_drag_data = Platform.event_drag_set
let drag_data = Platform.event_drag_get

(* ---- Browser: SSR-safe facade resolved by the linked Platform. Native = no-op/None;
   browser = js_of_ocaml. Safe anywhere; meaningful only in client contexts. *)
let now = Platform.now

module Time = Fur_time
module Url = Fur_url

module Browser = struct
  let focus = Platform.focus
  let scroll_to = Platform.scroll_to
  let local_get = Platform.local_get
  let local_set = Platform.local_set
  let local_remove = Platform.local_remove
  type rect = { left : float; top : float; width : float; height : float }
  let rect sel = Option.map (fun (left, top, width, height) -> { left; top; width; height }) (Platform.rect sel)
  let viewport = Platform.viewport
  let copy = Platform.clipboard_write
  let save_image = Platform.save_image
end

type attr = Attr of string * string | Handler of string * (unit -> unit)

(* Every vnode but a text carries [mark], by which {!node} knows it from any other value there is. *)
type mark = int ref
let mark : mark = ref 0
type vnode =
  | Text of string
  | Raw of mark * string  (* verbatim markup — server-only escape hatch (templates, head injection) *)
  | Elem of { mark : mark; tag : string; key : string option; attrs : attr list; children : vnode list }
  | Fragment of mark * vnode list
  | Comp of mark * comp
and comp = { cid : string; ckey : string option; setup : unit -> (unit -> vnode) }

let text s = Text s
let raw s = Raw (mark, s)
let frag l = Fragment (mark, l)
let h ?key tag attrs children = Elem { mark; tag; key; attrs; children }
let comp ~cid ?key setup = Comp (mark, { cid; ckey = key; setup })

(* ---- live props: setup runs once, the props stay current ----
   A parent's render re-runs and re-describes its children ([<Lane cards=(…)/>] → a fresh [Comp]
   whose setup thunk is [fun () -> Lane.make ~cards:… ()]). A KEPT child instance (same cid + key)
   must not re-run its setup (its signals, subscriptions and timers live there), yet it must see the
   new props — the React/Vue expectation. The fur ppx makes a component [make] with props call
   {!props} first: the props live in a per-instance cell; the render (and every function the setup
   defines) reads them from it. When the reconciler keeps an instance it re-evaluates the new
   [Comp]'s setup thunk in FEED mode: the arguments are evaluated (in the parent's render, which
   tracks them — the parent owns its prop expressions) and {!props} hands them to the kept instance's
   cell instead of running a second setup. [eq] (ppx-generated: field-wise [==]) skips a re-render
   when nothing the parent passed changed physically. *)
let feeding : (Obj.t -> unit) option ref = ref None        (* reconcile → props: deliver, don't set up *)
let feed_slot : (Obj.t -> unit) option ref option ref = ref None   (* instantiate ← props: the cell's setter *)

let props ~eq p k =
  match !feeding with
  | Some deliver ->
    feeding := None;
    deliver (Obj.repr p);
    fun () -> frag []
  | None ->
    let cell = signal ~eq p in
    (match !feed_slot with
     | Some slot -> feed_slot := None; slot := Some (fun x -> set cell (Obj.obj x))
     | None -> ());
    k cell
let on ev f = Handler (ev, f)
let attr k v = Attr (k, v)
let class_ v = Attr ("class", v)

(* what [string_of_int] gives, which asks printf on a server; in a browser it is the fast way *)
let int_text : int -> string =
  match Sys.backend_type with
  | Other _ -> string_of_int
  | Native | Bytecode ->
    fun n ->
      if n < 0 then string_of_int n
      else begin
        let rec digits n = if n < 10 then 1 else 1 + digits (n / 10) in
        let b = Bytes.create (digits n) in
        let rec put n i =
          Bytes.unsafe_set b i (Char.unsafe_chr (48 + (n mod 10)));
          if i > 0 then put (n / 10) (i - 1)
        in
        put n (Bytes.length b - 1);
        Bytes.unsafe_to_string b
      end

(* a number as markup writes it: 3 → "3", 2.5 → "2.5", 3. → "3" (never OCaml's "3."), nan/inf as JS *)
let number_text (f : float) =
  if Float.is_integer f && Float.abs f < 1e15 then
    if Float.abs f < 1e9 then int_text (int_of_float f) (* an int of the browser has 32 bits *) else Printf.sprintf "%.0f" f
  else if Float.is_nan f then "NaN"
  else if f = Float.infinity then "Infinity"
  else if f = Float.neg_infinity then "-Infinity"
  else
    (* up to three decimals, as a price has them: without printf, which takes ten times as long *)
    let n = f *. 1000. in
    if Float.is_integer n && Float.abs n < 1e9 then begin
      let n = int_of_float (Float.abs n) in
      let d = n mod 1000 in
      let digits, d = if d mod 100 = 0 then (1, d / 100) else if d mod 10 = 0 then (2, d / 10) else (3, d) in
      let d = int_text d in
      String.concat "" [ (if f < 0. then "-" else ""); int_text (n / 1000); "."; String.make (digits - String.length d) '0'; d ]
    end
    else Printf.sprintf "%.12g" f

(* an SVG number or length attribute — int | float | string, the same total coercion as [node] *)
let num (x : 'a) : string =
  let r = Obj.repr x in
  if Obj.is_int r then int_text (Obj.magic x)
  else if Obj.tag r = Obj.string_tag then (Obj.magic x : string)
  else if Obj.tag r = Obj.double_tag then number_text (Obj.magic x)
  else invalid_arg "Fur.num: an SVG number is an int, a float or a string"

(* ---- What stands between braces: {expr} ----
   A child is an int, a float, a string, a vnode or a list of these. OCaml has no type for that, so [node] looks at the
   value, and this is the one place where Fur does. Whatever is none of them is refused: a record is not read as if it were
   markup, and nothing but {!raw} gets into a page unescaped. What cannot be told apart is an int from a constant
   constructor: [None], [false] and [[]] are 0. The ppx therefore writes {!frag} around what it sees to be a list. *)
let not_a_child r =
  let what =
    if Obj.tag r = Obj.closure_tag then "a function (is an argument missing?)"
    else if Obj.tag r = 0 && Obj.size r = 1 then "a Some (match it, or use Option.value)"
    else if Obj.tag r = Obj.custom_tag then "an int64, an int32 or another number that has to be made a text first"
    else "a record, a tuple or a value of a type of your own (write the field, or make a text of it)"
  in
  invalid_arg ("Fur: {…} in markup is a text, a number, markup or a list of these, and this is " ^ what)

let rec node : 'a. 'a -> vnode = fun x ->
  let r = Obj.repr x in
  if Obj.is_int r then Text (int_text (Obj.magic x))
  else
    let tag = Obj.tag r in
    if tag = Obj.string_tag then Text (Obj.magic x)
    else if tag = Obj.double_tag then Text (number_text (Obj.magic x))
    else if tag > 4 || Obj.size r = 0 then not_a_child r
    else if Obj.field r 0 == Obj.repr mark then (Obj.magic x : vnode)
    else if tag = 0 && Obj.size r = 1 && is_text (Obj.field r 0) then (Obj.magic x : vnode)
    else if tag = 0 && Obj.size r = 2 then frag (nodes r r)
    else not_a_child r

and is_text r = (not (Obj.is_int r)) && Obj.tag r = Obj.string_tag

(* the list as it is, if all in it are vnodes already *)
and nodes whole r : vnode list =
  if Obj.is_int r then if r == Obj.repr 0 then [] else not_a_child whole
  else if Obj.tag r <> 0 || Obj.size r <> 2 then not_a_child whole
  else
    let first = Obj.field r 0 and others = Obj.field r 1 in
    let v = node first in
    let vs = nodes whole others in
    if Obj.repr v == first && Obj.repr vs == others then (Obj.obj r : vnode list) else v :: vs

(* the key of an element, an int or a string *)
let skey (x : 'a) : string =
  let r = Obj.repr x in
  if Obj.is_int r then int_text (Obj.magic x)
  else if is_text r then (Obj.magic x : string)
  else invalid_arg "Fur: a key is an int or a string"

(* JS-like list rendering order: each items (fun x -> …)  ==  items.map(x => …) *)
let each l f = List.map f l
let with_key k = function
  | Elem e -> Elem { e with key = Some k }
  | Comp (_, c) -> Comp (mark, { c with ckey = Some k })
  | v -> v
(* Flatten fragments AND coalesce adjacent text into one Text node. SSR serializes
   consecutive text (e.g. "iso — " ^ count ^ " todos") into a SINGLE DOM text node,
   so the client must present the same single child or hydration adoption desyncs. *)
let rec flatten l =
  let expanded = List.concat_map (function Fragment (_, xs) -> flatten xs | v -> [v]) l in
  let rec coalesce = function
    | Text a :: Text b :: rest -> coalesce (Text (a ^ b) :: rest)
    | x :: rest -> x :: coalesce rest
    | [] -> []
  in
  coalesce expanded

(* escape [s] into [b]: the clean runs between special characters are copied whole, so text with
   nothing to escape (most of a page) costs one blit *)
let escape_into b s =
  let n = String.length s in
  let flush from i = if i > from then Buffer.add_substring b s from (i - from) in
  let rec go from i =
    if i = n then flush from i
    else
      match String.unsafe_get s i with
      | '<' -> flush from i; Buffer.add_string b "&lt;"; go (i + 1) (i + 1)
      | '>' -> flush from i; Buffer.add_string b "&gt;"; go (i + 1) (i + 1)
      | '&' -> flush from i; Buffer.add_string b "&amp;"; go (i + 1) (i + 1)
      | '"' -> flush from i; Buffer.add_string b "&quot;"; go (i + 1) (i + 1)
      | _ -> go from (i + 1)
  in
  go 0 0
let escape s =
  let b = Buffer.create (String.length s + 16) in
  escape_into b s;
  Buffer.contents b
let is_void = function
  | "area" | "base" | "br" | "col" | "embed" | "hr" | "img" | "input" | "link" | "meta" | "source" | "track" | "wbr" -> true
  | _ -> false

(* ONE serializer. [style] is a per-element hook returning extra inline-style declarations to merge into
   the element — the seam the email inliner uses to flatten a stylesheet into [style=] attributes. The
   stylesheet decls go FIRST, so an explicit inline [style] (appended after) still wins per the cascade.
   Plain [to_html] passes a constant-[None] hook, so it serializes exactly as before. *)
let merge_style attrs extra =
  match extra with
  | None | Some "" -> attrs
  | Some s ->
    if List.exists (function Attr ("style", _) -> true | _ -> false) attrs then
      List.map (function Attr ("style", e) -> Attr ("style", s ^ ";" ^ e) | a -> a) attrs
    else Attr ("style", s) :: attrs

(* ONE pass into ONE buffer. (It used to build every element as a string from its children's strings,
   so each level of nesting copied its whole subtree again: allocation grew with page size times tree
   depth, and a 90 KB page spent its tail latency in the GC.) [style = None] skips building the
   per-element attribute list the hook would need. *)
let html_into b (style : (tag:string -> attrs:(string * string) list -> string option) option) v =
  let rec go = function
    | Text s -> escape_into b s
    | Raw (_, s) -> Buffer.add_string b s
    | Fragment (_, l) -> List.iter go l
    | Comp (_, c) -> go ((c.setup ()) ())   (* SSR: run setup + render once, no reactivity *)
    | Elem { tag; attrs; children; _ } ->
      let attrs =
        match style with
        | None -> attrs
        | Some style ->
          let plain = List.filter_map (function Attr (k, v) -> Some (k, v) | Handler _ -> None) attrs in
          merge_style attrs (style ~tag ~attrs:plain)
      in
      Buffer.add_char b '<'; Buffer.add_string b tag;
      List.iter (function
          | Attr (k, v) -> Buffer.add_char b ' '; Buffer.add_string b k; Buffer.add_string b "=\""; escape_into b v; Buffer.add_char b '"'
          | Handler _ -> ()) attrs;
      if is_void tag then Buffer.add_string b "/>"
      else begin
        Buffer.add_char b '>';
        List.iter go children;
        Buffer.add_string b "</"; Buffer.add_string b tag; Buffer.add_char b '>'
      end
  in
  go v

(* A page is written into the buffer of the page before, which has grown to its size: nothing is copied while it grows, and
   the GC has less to do. It is taken away meanwhile, since a page may render another one within. A huge one is not kept. *)
let written write =
  let rt = rt () in
  let b = match rt.paper with Some b -> rt.paper <- None; b | None -> Buffer.create 4096 in
  write b;
  let html = Buffer.contents b in
  if String.length html <= 1_000_000 then (Buffer.clear b; rt.paper <- Some b);
  html

let html_with style v = written (fun b -> html_into b (Some style) v)
let to_html v = written (fun b -> html_into b None v)
let to_html_of make = to_html (make () ())   (* a component's setup () then render () → HTML, in one call *)
let to_html_styled ~style v = html_with style v

(* A full HTML document: the only thing to_html can't express is the doctype. A
   server-only template is just a vnode rooted at <html>; this renders it. *)
let document v = written (fun b -> Buffer.add_string b "<!doctype html>"; html_into b None v)

(* ---- Head: data-driven, reactive head management (à la Vue's @unhead) ----

   Any component registers a contribution in its SETUP via [Head.use (fun () -> [...])].
   The closure is a reactive effect, so reading a signal inside it makes that head
   entry DYNAMIC. Contributions register in depth-first tree order (a parent's setup
   runs before its children's), and [resolve] keeps the LAST occurrence per key — so
   a deeper/later component overrides a shallower one ("deepest wins").

   Rehydration safety: this is isomorphic code (identical on server + client). SSR
   emits each resolved tag with data-fh="<content-key>"; the client reconciles
   document.head keyed by that same key. Same inputs -> same resolve -> the client's
   first pass is a no-op. Defaults therefore belong in the app tree (e.g. App's
   setup), NOT baked server-only into the template, or the two sides would disagree. *)
module Head = struct
  type tag =
    | Title of string
    | Meta of (string * string) list   (* attribute pairs, e.g. ["name","description"; "content",c] *)
    | Link of (string * string) list
    | Script of (string * string) list * string  (* attrs * inline body ("" if external) *)
    | Json_ld of string                (* the JSON for <script type="application/ld+json">, script-safe *)
    | Lang of string                   (* the document's language: <html lang>, not a <head> tag *)

  (* typed tag builders — for dynamic batches via [use] (read like markup, stay data) *)
  module Tag = struct
    let title s = Title s
    (* THE generic meta builder — give [~name] (a name-meta: description / robots / viewport / theme-color)
       or [~property] (a property-meta: Open Graph's og:*, article:*, …). There is deliberately no
       per-vocabulary sugar (no [og]/[twitter]/…) — you write the property string, and one builder covers
       every meta vocabulary without opening that pandora's box. *)
    let meta ?name ?property content =
      let key =
        match property with
        | Some p -> [ ("property", p) ]
        | None -> ( match name with Some n -> [ ("name", n) ] | None -> [] )
      in
      Meta (key @ [ ("content", content) ])
    let link ~rel ?(attrs = []) href = Link (("rel", rel) :: ("href", href) :: attrs)
    let script ?(attrs = []) ?(body = "") () = Script (attrs, body)
    (* plain JSON with every '<' as \u003c: the same value to a JSON parser (a '<' can only sit inside a
       string), and the body can never close its <script> early or open a comment *)
    let json_ld v =
      let j = Sift.json_of_bson v in
      Json_ld (if String.contains j '<' then String.concat "\\u003c" (String.split_on_char '<' j) else j)
    let lang code = Lang code
  end

  (* the registry: ordered (source-id, tags) (a later source overrides an earlier) + the slot-id
     allocator. PER-REQUEST: fiber-local on the concurrent native server (via the Platform's render
     context — the SAME one Data uses, so one binding isolates both), a single global on the browser
     (one document). Lazily created on first use; the Obj cast is sound + contained here (only Head
     ever stores/reads this slot, always as a [ctx]). This is what stops one request's <title> from
     leaking into another's on the parallel server. *)
  type ctx = { sources : (int * tag list) list signal; counter : int ref }

  let ctx () : ctx =
    match Platform.slot_get "head" with
    | Some o -> (Obj.obj o : ctx)
    | None ->
      let c = { sources = signal []; counter = ref 0 } in
      Platform.slot_set "head" (Obj.repr c);
      c

  (* the reactive registry for THIS request (server) / document (browser) — the client head reconciler
     subscribes to it. On the browser it is the one stable global signal; on the server, per-request. *)
  let sources () : (int * tag list) list signal = (ctx ()).sources

  (* Register a reactive contribution. Call ONCE per instance, in setup (it allocates
     a stable slot id). The effect recomputes [f] whenever a signal it read changes. *)
  let use (f : unit -> tag list) : unit =
    let { sources; counter } = ctx () in
    let id = !counter in
    incr counter;
    let eff =
      mk_reaction (fun () ->
          let tags = f () in
          let cur = peek sources in
          set sources
            (if List.mem_assoc id cur
             then List.map (fun (i, t) -> if i = id then (i, tags) else (i, t)) cur
             else cur @ [ (id, tags) ]))
    in
    run_effect eff;
    (* on unmount: stop reacting AND drop this slot so its tags disappear *)
    on_cleanup (fun () ->
      dispose eff;
      set sources (List.filter (fun (i, _) -> i <> id) (peek sources)))

  (* one-liner registrants for the common (static) case — Head.title "x" instead of
     Head.use (fun () -> [Head.Tag.title "x"]). Use [use] for dynamic/multi-tag. *)
  let one t = use (fun () -> [ t ])
  let title s = one (Tag.title s)
  let description s = one (Tag.meta ~name:"description" s)
  let meta ?name ?property v = one (Tag.meta ?name ?property v)
  let link ~rel ?attrs href = one (Tag.link ~rel ?attrs href)
  let json_ld j = one (Tag.json_ld j)
  let lang code = one (Tag.lang code)

  (* a content fingerprint for keys: rendered into the SSR head (data-fh) and recomputed in the
     browser, so it must agree native ↔ jsoo — [Hashtbl.seeded_hash] on a string is specified to (the
     stdlib's portable hash; jsoo's runtime mirrors it), and two seeds give 60 bits. (Digest/MD5 here
     cost every client bundle the md5 runtime.) *)
  let fingerprint s = Printf.sprintf "%08x%08x" (Hashtbl.seeded_hash 1 s) (Hashtbl.seeded_hash 2 s)

  (* the content-key that identifies a tag for dedupe + DOM reconciliation *)
  let tag_key = function
    | Title _ -> "title"
    | Meta a -> "meta:" ^ (match List.assoc_opt "name" a with
        | Some n -> n
        | None -> (match List.assoc_opt "property" a with
            | Some p -> p | None -> fingerprint (String.concat "|" (List.map (fun (k,v) -> k ^ "=" ^ v) a))))
    | Link a ->
      (* rel + href name a link; hreflang/media/sizes tell apart the links that share both — the English
         alternate and [x-default] pointing at one URL, a stylesheet per media, an icon per size *)
      let get k = Option.value ~default:"" (List.assoc_opt k a) in
      let variant = String.concat "" (List.filter_map (fun k -> Option.map (fun v -> ":" ^ k ^ "=" ^ v) (List.assoc_opt k a)) [ "hreflang"; "media"; "sizes" ]) in
      "link:" ^ get "rel" ^ ":" ^ get "href" ^ variant
    | Script (a, b) -> "script:" ^ (match List.assoc_opt "src" a with Some s -> s | None -> fingerprint b)
    | Json_ld j -> "jsonld:" ^ fingerprint j
    | Lang _ -> "lang"

  (* flatten all contributions in order, then keep the LAST tag per key *)
  let resolve srcs =
    let all = List.concat_map snd srcs in
    let rec dedupe seen acc = function
      | [] -> acc
      | t :: rest ->
        let k = tag_key t in
        if List.mem k seen then dedupe seen acc rest else dedupe (k :: seen) (t :: acc) rest
    in
    dedupe [] [] (List.rev all)  (* reversed: last occurrence wins, result restored to order *)

  let attrs_str a = String.concat "" (List.map (fun (k, v) -> Printf.sprintf " %s=\"%s\"" k (escape v)) a)

  (* the language the page declared (the last [lang] wins, like [title]), if any *)
  let resolved_lang () = List.find_map (function Lang l -> Some l | _ -> None) (resolve (peek (ctx ()).sources))

  (* server render: a string of resolved head tags, each marked with its key (the language is not a
     head tag — the document puts it on <html> via [Doc.lang]) *)
  let to_ssr () =
    resolve (peek (ctx ()).sources)
    |> List.filter (function Lang _ -> false | _ -> true)
    |> List.map (fun t ->
        let k = tag_key t in
        match t with
        | Title s -> Printf.sprintf "<title data-fh=\"%s\">%s</title>" k (escape s)
        | Meta a -> Printf.sprintf "<meta data-fh=\"%s\"%s>" k (attrs_str a)
        | Link a -> Printf.sprintf "<link data-fh=\"%s\"%s>" k (attrs_str a)
        | Script (a, b) -> Printf.sprintf "<script data-fh=\"%s\"%s>%s</script>" k (attrs_str a) b
        | Json_ld j -> Printf.sprintf "<script data-fh=\"%s\" type=\"application/ld+json\">%s</script>" k j
        | Lang _ -> "")
    |> String.concat ""
end

(* ---- Data: isomorphic, reactive resources (à la SolidJS createResource) ----

   A resource is a SIGNAL of state — never awaited mid-render. The component reads
   it reactively (with a fallback while loading), and the async result's only job is
   to [set] the signal. That single idea dissolves the Eio<->Promise mismatch: each
   platform resolves into a [set], nothing blocks the render.

   The same keyed table serves SSR-embed and client-seed (Meteor fast-render):
   - SERVER: the driver fills [seed] (= the request's data context) by actually
     running fetches in Eio fibers, then serializes it into the page.
   - CLIENT: [seed] is loaded from window.__FUR_DATA__. A resource whose key is
     present resolves SYNCHRONOUSLY (no fetch, no loading flash, hydration matches),
     and the entry is consumed so later/dynamic fetches hit the network for real.

   The [source] hook is the only platform split (the SOURCE functor, as a ref): on
   the server it forks an Eio fiber; on the client it does a real fetch. *)
(* request-scoped singletons: a slot in the render context's [locals] (fiber-local per SSR request, one
   global in the browser). Keys are unique per [key ()] and carry their type, so the cast is sound. *)
module Per_render = struct
  type 'a key = string

  let next = Atomic.make 0
  let key () = "local:" ^ string_of_int (Atomic.fetch_and_add next 1)
  let get (k : 'a key) : 'a option = Option.map Obj.obj (Platform.slot_get k)
  let set (k : 'a key) (v : 'a) = Platform.slot_set k (Obj.repr v)
  let get_or k make = match get k with Some v -> v | None -> let v = make () in set k v; v
end

module Data = struct
  (* a resource is Loading until its json arrives, then Ready. There is deliberately no Failed
     state YET: the platform source callback only delivers success, so a failed fetch keeps the
     resource Loading and readers keep serving [fallback] — degrade, never crash. Surfacing fetch
     errors means widening the public [set_source] contract; do that as a feature, not here. *)
  type 'a state = Loading | Ready of 'a
  type 'a t = { st : 'a state signal; key : string; decode : string -> 'a; fallback : 'a }

  (* key -> raw payload string. Client: seeded from __FUR_DATA__, consumed once.
     Server: the per-request data context the driver fills + serializes. *)
  (* IMPORTANT: per-request state — [seed] AND [source] below are the request's data
     context + fetch strategy; both must be fiber-local on the concurrent server (two
     requests fetching different data would otherwise share one table). *)
  (* The per-request seed table + fetch source live in the platform: FIBER-LOCAL on the concurrent
     native server (so simultaneous SSR requests never share a table), a single global on the browser
     / outside an Eio run. [with_context] establishes a fresh per-request context (the SSR driver
     wraps each concurrent render in it). This keeps the resource/value/refetch API identical. *)
  let seed_table () = Platform.seed_table ()

  (* what was asked for in this context before anybody rendered: by the function that makes the view *)
  let early : (string * (string -> unit)) list Per_render.key = Per_render.key ()

  let with_context f =
    Platform.with_data_context (fun () ->
        if !is_browser then f ()
        else begin
          let scope : (unit -> unit) list ref = ref [] in
          Platform.slot_set render_scope_slot (Obj.repr scope);
          Platform.set_data_source (fun key tell -> Per_render.set early ((key, tell) :: Option.value (Per_render.get early) ~default:[]));
          Fun.protect f ~finally:(fun () ->
              (* newest first, as an unmount runs them; one failing cleanup never skips the rest *)
              List.iter (fun g -> try g () with _ -> ()) !scope;
              scope := [])
        end)
  let put_seed k v = Hashtbl.replace (seed_table ()) k v
  let take_seed k =
    let s = seed_table () in
    match Hashtbl.find_opt s k with
    | None -> None
    | Some v -> if !is_browser then Hashtbl.remove s k; Some v  (* client consumes; server keeps for pass 2 + embed *)
  let clear_seed () = Hashtbl.clear (seed_table ())

  (* platform SOURCE: deliver a key's raw payload to a continuation. Default no-op
     (overridden by the server driver / the client fetch binding via [set_source]). *)
  let set_source f = Platform.set_data_source f

  let resource ~key ?(client_only = false) ~fallback ~decode () =
    let initial, fetch_now =
      match take_seed key with
      | Some json -> (Ready (decode json), false)              (* seed/ctx hit: synchronous *)
      | None -> (Loading, not (client_only && not !is_browser)) (* server skips browser-only data *)
    in
    let st = signal initial in
    if fetch_now then (Platform.data_source ()) key (fun json -> set st (Ready (decode json)));
    { st; key; decode; fallback }

  (* common case: string payload (no decoder). [Data.string "/api/x" ~fallback:"…" ()] *)
  let string key ?(fallback = "") ?(client_only = false) () =
    resource ~key ~client_only ~fallback ~decode:Fun.id ()

  (* TYPED resource over a Sift codec: [Data.model codec "/api/x" ~fallback ()] decodes the seeded /
     fetched JSON with [Sift.decode_json codec] (the relaxed-JSON decode + the model's full validation),
     SSR-seeded + refetchable like {!string} but yielding the typed ['a]. A malformed / invalid payload
     falls back to [fallback] (the resource never crashes the UI on foreign garbage) — the same skip
     posture {!Live.find_c} takes. The codec is the SAME ['a Sift.t] the server's [Sift.encode_json]
     produced, so wire shape = model shape with no second serializer. *)
  let model codec key ?(client_only = false) ~fallback () =
    resource ~key ~client_only ~fallback
      ~decode:(fun json -> match Sift.decode_json codec json with Ok v -> v | Error _ -> fallback) ()

  (* ---- the data of a component, whose fetcher stands beside it ----
     The server runs the fetcher between two passes of a render, and what it gives goes into the page. To have it anew the browser asks
     the page that is open, by the page's own address, and says in the query which value it wants. So whoever guards the page guards its
     data, and the fetcher knows the visitor and the props of that page. The fetchers belong to the render: nobody else gets at them, and
     they are gone with it. *)
  module Server_only = struct
    (* there is no Sift of it, so it cannot get into a page; and the ppx leaves it out of the browser's copy *)
    type 'a t = Fetch of (unit -> 'a)

    let fn (f : unit -> 'a) : 'a t = Fetch f
    let run (Fetch f : 'a t) : 'a = f ()
  end

  type fetcher = { is_json : bool; run : unit -> string }

  let fetchers : (string, fetcher) Hashtbl.t Per_render.key = Per_render.key ()

  (* As with every resource the key is the address: here of the page that is open, with this in its query. *)
  let parameter = "fennec-data="
  let local_key name = "?" ^ parameter ^ Fur_url.encode name

  let asked target =
    match String.split_on_char '?' target with
    | [] | [ _ ] -> (target, None)
    | path :: query -> (
      match List.partition (String.starts_with ~prefix:parameter) (String.split_on_char '&' (String.concat "?" query)) with
      | [], _ -> (target, None)
      | first :: _, others ->
        let from = String.length parameter in
        ( (if others = [] then path else path ^ "?" ^ String.concat "&" others),
          Some (local_key (Fur_url.decode (String.sub first from (String.length first - from)))) ))

  let fetch key =
    let given { is_json; run } =
      if not (Hashtbl.mem (seed_table ()) key) then put_seed key (run ());
      let text = Hashtbl.find (seed_table ()) key in
      if is_json then `Json text else `Text text
    in
    Option.bind (Per_render.get fetchers) (fun all -> Option.map given (Hashtbl.find_opt all key))

  (* What was asked for in one pass is fetched before the next one, and the pass that asks for nothing new is the page. *)
  let rendered ?(source = fun _ -> None) ?(same = false) render =
    let asked_for = ref (if same then Option.value (Per_render.get early) ~default:[] else []) and tried = Hashtbl.create 8 in
    let before = Platform.data_source () in
    set_source (fun key tell ->
        if (not (Hashtbl.mem tried key)) && (same || not (List.mem_assoc key !asked_for)) then
          asked_for := (key, if same then tell else ignore) :: !asked_for);
    let give (key, tell) =
      if not (Hashtbl.mem tried key) then begin
        Hashtbl.replace tried key ();
        if fetch key = None then Option.iter (put_seed key) (source key)
      end;
      Option.iter tell (Hashtbl.find_opt (seed_table ()) key)
    in
    let rec passes n =
      let html = render () in
      match List.rev !asked_for with
      | [] -> html
      | _ when n > 16 -> html
      | batch -> asked_for := []; List.iter give batch; passes (n + 1)
    in
    Fun.protect ~finally:(fun () -> set_source before) (fun () -> passes 0)

  let answer key =
    match fetch key with
    | Some (`Json json) -> `Json (200, json)
    | Some (`Text text) -> `Text (200, text)
    | None -> `Text (404, "fennec: no component that the server renders on this page has a Data.local of this name")

  let declare name fetcher =
    match (Sys.backend_type, Platform.slot_get render_scope_slot) with
    | Other _, _ ->
        (* the ppx leaves the fetcher out of web/'s copy for the browser; here it did not, and everybody can read it *)
        failwith
          ("fennec: the server's fetcher of " ^ name ^ " is in the browser's bundle, with everything it uses. Write it in a \
            component of web/, whose copy for the browser is made without it")
    | _, None -> () (* outside of a render there is no page that could have it *)
    | _, Some _ -> Hashtbl.replace (Per_render.get_or fetchers (fun () -> Hashtbl.create 8)) (local_key name) fetcher

  let local_client name ~(fallback : string) : string t = string (local_key name) ~fallback ()
  let model_local_client codec name ~(fallback : 'a) : 'a t = model codec (local_key name) ~fallback ()

  let local name ~fallback (fetcher : string Server_only.t) =
    declare name { is_json = false; run = (fun () -> Server_only.run fetcher) };
    local_client name ~fallback

  let model_local codec name ~fallback (fetcher : 'a Server_only.t) =
    declare name { is_json = true; run = (fun () -> Sift.encode_json codec (Server_only.run fetcher)) };
    model_local_client codec name ~fallback

  (* reactive readers (each subscribes via get) *)
  let value r = match get r.st with Ready v -> v | _ -> r.fallback  (* fallback until ready *)
  let loading r = match get r.st with Loading -> true | _ -> false
  (* an explicit, dynamic refetch always hits the network (bypasses the seed) *)
  let refetch r = set r.st Loading; (Platform.data_source ()) r.key (fun json -> set r.st (Ready (r.decode json)))

  (* [s] as a JavaScript string into [b], the clean runs copied whole (as [escape_into] does): the documents of a
     live list are most of a page *)
  let js_string_into b s =
    let n = String.length s in
    let flush from i = if i > from then Buffer.add_substring b s from (i - from) in
    let rec go from i =
      if i = n then flush from i
      else
        match String.unsafe_get s i with
        | '"' -> flush from i; Buffer.add_string b "\\\""; go (i + 1) (i + 1)
        | '\\' -> flush from i; Buffer.add_string b "\\\\"; go (i + 1) (i + 1)
        | '\n' -> flush from i; Buffer.add_string b "\\n"; go (i + 1) (i + 1)
        | '\r' -> flush from i; Buffer.add_string b "\\r"; go (i + 1) (i + 1)
        | '<' -> flush from i; Buffer.add_string b "\\u003c"; go (i + 1) (i + 1)  (* never let a value close the <script> *)
        | _ -> go from (i + 1)
    in
    Buffer.add_char b '"'; go 0 0; Buffer.add_char b '"'

  (* serialize the data context to a <script>-safe JS assignment *)
  let to_script () =
    let seeds = seed_table () in
    let quoted text = String.length text * 3 / 2 in  (* JSON is full of quotes *)
    let b = Buffer.create (Hashtbl.fold (fun key json size -> size + quoted key + quoted json + 8) seeds 32) in
    Buffer.add_string b "window.__FUR_DATA__={";
    let rest = ref false in
    Hashtbl.iter (fun key json ->
        if !rest then Buffer.add_char b ',';
        rest := true;
        js_string_into b key; Buffer.add_char b ':'; js_string_into b json) seeds;
    Buffer.add_char b '}';
    Buffer.contents b
end

(* ---- CSRF, isomorphic: a form in ANY page — a static one, a handler, a hydrated SPA — carries the token
   the same way. On the server the provider (installed by the framework over the request's Csrf paw)
   mints the token and puts it in this render's data seed; the browser reads it back from the seed (and
   keeps it: a later client-side render of the same form needs it again). Only a page that renders a
   field mints one, so pages without forms never start a session. *)
module Csrf = struct
  let field_name = "_csrf_token"  (* Paw.Csrf's default body field *)
  let seed_key = "__fur_csrf"
  let provider : (unit -> string option) ref = ref (fun () -> None)
  let set_provider f = provider := f
  let kept : string option ref = ref None  (* browser only: the token the page was served with *)

  let token () =
    if !is_browser then (
      (match Data.take_seed seed_key with Some t -> kept := Some t | None -> ());
      !kept)
    else
      match !provider () with
      | Some t -> Data.put_seed seed_key t; Some t
      | None -> None

  let field () =
    match token () with
    | Some t -> h "input" [ attr "type" "hidden"; attr "name" field_name; attr "value" t ] []
    | None -> text ""
end

let csrf_field = Csrf.field


let%test "csrf_field: empty without a provider; with one, the token rides the field AND the render's seed" =
  let empty = to_html (csrf_field ()) = "" in
  Data.clear_seed ();
  Csrf.set_provider (fun () -> Some "tok-1");
  let html = to_html (csrf_field ()) in
  let seeded = Hashtbl.find_opt (Data.seed_table ()) Csrf.seed_key = Some "tok-1" in
  Csrf.set_provider (fun () -> None);
  Data.clear_seed ();
  empty && html = {|<input type="hidden" name="_csrf_token" value="tok-1"/>|} && seeded

(* ---- Matcher: a path and the patterns it could be of, as Paw's routes have it (Paw_pattern) ---- *)
module Matcher = struct
  type params = (string * string) list
  let segments = Paw_path.split
  let match_one ~pattern path : params option = Paw_pattern.read (Paw_pattern.of_string pattern) (segments path)
  let find routes path = List.find_map (fun (pattern, v) -> Option.map (fun params -> (v, params)) (match_one ~pattern path)) routes
  let param (params : params) name = List.assoc_opt name params
end

(* ---- Router: base-aware, reactive, isomorphic ----

   An app is mounted at a BASE prefix (""/"/admin"/"/shop"). It declares routes
   RELATIVE to that base ("/products/:id"), so it's location-transparent: the same
   app works at any base. The base is injected once, never baked into patterns.

   - Server: the dispatcher strips the base, sets [current] to the relative path,
     renders the outlet. (One mount table; longest base prefix wins.)
   - Client: [set_path] relativizes window.location; the outlet re-renders on the
     [current] signal; [navigate]/click-interception pushState within scope.
   - [href]/[build] do REVERSE routing (named route + params -> URL), so links are
     derived from the route table, not fragile hardcoded strings. *)
(* the three refusals every layer shares — a record that isn't there (or isn't there FOR YOU: hidden reads
   the same as absent), an action you may not take, and input that can't be taken as given. Declared
   here, at the bottom of the stack, so a page render, a method, a form, a publication and a plain route
   all answer them alike: the app's not-found page with a 404, a 403 with the reason, a 422 with the
   reason (a form shows it on its field). *)
exception Missing
exception Forbidden of string
exception Invalid of { field : string option; reason : string }

module Router = struct
  (* a page is just a component (unit -> render). Its route params come from the
     ambient `param` accessor, so pages and components have the SAME shape. *)
  type page = unit -> (unit -> vnode)
  type route = { pattern : Paw_pattern.t; name : string; page : page }
  type t = { base : string; mutable routes : route list; not_found : page option;
             current : string signal; mutable cur_params : Matcher.params;
             search : (string * string) list signal;  (* the current URL's query, decoded *)
             (* set by [outlet] on every render: true when the current path matched no route (so the
                not_found fallback — or an empty outlet — rendered). The SSR driver reads it after
                rendering to return a 404 status for an unmatched page. *)
             mutable last_not_found : bool }

  (* IMPORTANT: per-request state — `current`/`cur_params` (the active path + its
     params) and `active` below are per-render. A module-global router instance is
     fine on the client (one document) but on the concurrent server two requests
     would fight over them; make them fiber-local (resolve the router from the
     request context) before going live. *)
  let make ?(base = "") ?not_found () =
    { base; routes = []; not_found; current = signal "/"; cur_params = []; search = signal [];
      last_not_found = false }

  (* the ACTIVE app for THIS render — lets pages/components reach the router (for p, param, href) without
     importing it, so there's no instance/registration cycle. PER-REQUEST: stored in the fiber-local
     render context (the browser keeps the single global, one document), so concurrent server renders
     never fight over it. The server activates a per-request CLONE (see [clone_for_render]) so the path
     signal is per-request too. The Obj cast is sound + contained here (only Router stores/reads "router"). *)
  let activate (t : t) = Platform.slot_set "router" (Obj.repr t)

  let current () : t =
    match Platform.slot_get "router" with
    | Some o -> (Obj.obj o : t)
    | None -> failwith "Router: no active app (call activate)"

  (* a per-request copy of the app router for a SERVER render: same routes, but its OWN path signal +
     params, so two concurrent requests to the same app never share (and corrupt) the current path. *)
  let clone_for_render (t : t) : t =
    { t with current = signal "/"; cur_params = []; search = signal []; last_not_found = false }

  (* did the LAST outlet render fall through to the not_found route (no pattern matched the current
     path)? The SSR driver reads this after rendering to choose the HTTP status (404 vs 200). Per-request
     on the server (each render uses a [clone_for_render] with its own flag), so concurrent requests
     never share it; the browser keeps the single global, one document. *)
  let rendered_not_found (t : t) : bool = t.last_not_found

  (* the path whose page raised {!Missing} rides in the render's seed: the SSR retry renders the
     not_found page in its place, and so does the browser's first render of the SAME path (the SSR 404
     and the hydrated page agree); navigating anywhere else renders as usual *)
  let missing_key = "__fur_missing"
  let render_missing (t : t) = Data.put_seed missing_key (peek t.current)
  let is_missing rel = Hashtbl.find_opt (Data.seed_table ()) missing_key = Some rel
  (* let a MATCHED page declare itself a miss (e.g. /post/:slug where the slug has no article), so the SSR
     driver returns a real 404 instead of a soft-200. Sets the active router's flag; the outlet re-sets it
     false on each render pass when the route matches, so a page must call this on every render where the
     record is absent (the natural shape: it renders its not-found view AND calls this in the same branch). *)
  let mark_not_found () = (current ()).last_not_found <- true

  let page ?name pattern p t =
    t.routes <- t.routes @ [ { pattern = Paw_pattern.of_string pattern; name = Option.value name ~default:pattern; page = p } ];
    t

  (* the first route that takes a relative path, and what stands in its holes *)
  let route t rel =
    let names = Paw_path.split rel in
    List.find_map (fun r -> Option.map (fun params -> (r, params)) (Paw_pattern.read r.pattern names)) t.routes

  let relativize base abs =
    if base = "" || base = "/" || not (Paw_path.covers base abs) then abs
    else match String.sub abs (String.length base) (String.length abs - String.length base) with "" -> "/" | rel -> rel
  let absolutize base rel =
    if base = "" || base = "/" then rel else if rel = "/" then base else base ^ rel

  (* does one of this app's routes match [href] (an absolute path, query/hash ignored)? A miss is not
     this app's page — a server form, a handler, another app on the host, a real 404 — so the client
     router leaves it to a full page load instead of rendering its own not-found for it *)
  let handles (t : t) (href : string) : bool =
    let cut = match String.index_opt href '?', String.index_opt href '#' with
      | Some i, Some j -> String.sub href 0 (min i j)
      | Some i, None | None, Some i -> String.sub href 0 i
      | None, None -> href
    in
    (* with two slashes at its beginning it names another host *)
    let of_this_host = String.starts_with ~prefix:"/" cut && not (String.starts_with ~prefix:"//" cut) in
    let path = Paw_path.plain cut in
    of_this_host && Paw_path.covers t.base path && Option.is_some (route t (relativize t.base path))

  (* a query string → decoded pairs, like a form (see Fur_url.parse) *)
  let parse_query = Fur_url.parse

  let base t = t.base                          (* the app's mount prefix *)
  let current_path t = get t.current          (* reactive: relative path *)
  (* [abs] is a request TARGET: the path, maybe with [?query] (and a [#fragment], which never reaches a
     server and is ignored). Routes match the path alone; the query feeds [query]/[query_params]. The path of
     a request is plain, and here that of the browser becomes it: both sides render the same page of it. *)
  let set_path t abs =
    let abs = match String.index_opt abs '#' with Some i -> String.sub abs 0 i | None -> abs in
    let path, q =
      match String.index_opt abs '?' with
      | None -> (abs, "")
      | Some i -> (String.sub abs 0 i, String.sub abs (i + 1) (String.length abs - i - 1))
    in
    set t.current (relativize t.base (Paw_path.plain path));
    set t.search (parse_query q)
  let query_params t = get t.search           (* reactive: the current query, decoded *)
  let set_params t params = t.cur_params <- params

  (* reverse routing: build the RELATIVE path for a named route + params *)
  let build t name args =
    match List.find_opt (fun r -> r.name = name) t.routes with
    | None -> failwith ("router: unknown route " ^ name)
    | Some r -> Paw_pattern.fill r.pattern args
  (* absolute (base-prefixed) href for a named route *)
  let href t name args = absolutize t.base (build t name args)
  let at base pattern args = absolutize base Paw_pattern.(fill (of_string pattern) args)

  (* What Printf makes of a format, with each hole through [hole]: of its result nobody can tell any more whether a slash is
     one of the format or belongs to a name that was put in. *)
  let rec print ~hole b (made : (unit, string) CamlinternalFormat.acc) =
    let add before s = print ~hole b before; Buffer.add_string b s in
    match made with
    | End_of_acc -> ()
    | Acc_string_literal (before, s) -> add before s
    | Acc_char_literal (before, c) -> add before (String.make 1 c)
    | Acc_data_string (before, s) -> add before (hole s)
    | Acc_data_char (before, c) -> add before (hole (String.make 1 c))
    | Acc_delay (before, f) -> add before (hole (f ()))
    | Acc_formatting_lit (before, lit) -> add before (CamlinternalFormat.string_of_formatting_lit lit)
    | Acc_formatting_gen (before, _) | Acc_flush before -> add before ""
    | Acc_invalid_arg (_, why) -> invalid_arg why

  (* Typed, base-aware path building — the Phoenix [~p"/users/#{id}"] flavour, but
     leaning on OCaml's already-typed format strings (the %d/%s IS the type).
     [path] is for IN-APP links: typesafe holes, the base is auto-prefixed, and the
     built path is dev-checked against the route table (a typo fails fast — "knows
     its allowed paths"). [ext] is the OUTER-REACH escape hatch: a raw url with no
     base and no check, for linking to other apps / external sites. *)
  let path t (CamlinternalFormatBasics.Format (fmt, _) : ('a, unit, string) format) : 'a =
    let link made =
      let written hole =
        let b = Buffer.create 64 in
        print ~hole b made;
        let s = Buffer.contents b in
        let path = match Seq.find (fun (_, c) -> c = '?' || c = '#') (String.to_seqi s) with Some (i, _) -> i | None -> String.length s in
        (Paw_path.plain (String.sub s 0 path), String.sub s path (String.length s - path))
      in
      let path, query = written Paw_path.encode in
      let spread path = List.find_map (fun r -> Paw_pattern.spread r.pattern path) t.routes in
      let path =
        match spread path with
        | Some path -> path
        (* the value is one that no path can have, as ""; that is no mistake of the link, and no reason for the page to fail *)
        | None when Option.is_some (spread (fst (written (fun v -> if Paw_path.is_name v then Paw_path.encode v else "_")))) -> path
        | None -> failwith (Printf.sprintf "router: path %S matches no route (use Router.ext for outer reach)" path)
      in
      absolutize t.base path ^ query
    in
    CamlinternalFormat.make_printf link End_of_acc fmt
  let ext fmt = Printf.sprintf fmt

  (* navigation: push history via the linked platform, sync the path, run mounts.
     [sync_path] is the popstate path (already navigated; no push). No runtime hook.
     The path-set is wrapped in [flush_sync] so the outlet re-renders SYNCHRONOUSLY and the new
     page's components mount (queuing their [on_mount]s) BEFORE [flush_mounts] runs them — under
     the batched scheduler a bare [set] would defer the re-render to a microtask, leaving the new
     mounts unflushed. *)
  let sync_path abs = flush_sync (fun () -> set_path (current ()) abs); flush_mounts ()
  (* in the browser, a path this app has no page for (a server form, another app, a real 404) is a full
     page load — the same rule a clicked link follows *)
  let navigate abs =
    if !is_browser && not (handles (current ()) abs) then Platform.location_assign abs
    else (Platform.push_state abs; sync_path abs)

  (* the routed outlet: a component that reactively renders the matched page,
     keyed by the relative path so a path change swaps the page instance *)
  let outlet t : vnode =
    comp ~cid:"__router_outlet" (fun () -> fun () ->
      let rel = get t.current in
      match (if is_missing rel then None else route t rel) with
      | Some (r, params) -> t.last_not_found <- false; t.cur_params <- params; comp ~cid:rel r.page
      (* the unmatched path binds as the tail, like a matched catch-all's: no leading slash *)
      | None -> t.last_not_found <- true; t.cur_params <- Option.get (Matcher.match_one ~pattern:"/*" rel);
        (match t.not_found with
         | Some pg -> comp ~cid:("__nf:" ^ rel) pg
         | None -> text ""))

  (* ambient param access for the active app's current route (page reads `param "id"`
     instead of receiving + destructuring a params assoc) *)
  let param name = Matcher.param (current ()).cur_params name
  let param_or name d = match param name with Some v -> v | None -> d
end

(* the active app's URL query — isomorphic (the request's during SSR, [location.search] in the browser)
   and reactive (a navigation that changes it re-renders what read it) *)
let query_params () = Router.query_params (Router.current ())
let query name = List.assoc_opt name (query_params ())

(* the current URL's path, absolute (the app's base included, no query) — isomorphic and reactive like
   [query]: the request's during SSR, [location.pathname] in the browser *)
let pathname () =
  let r = Router.current () in
  Router.absolutize (Router.base r) (Router.current_path r)

(* the flash: the one-line message a redirect carried to the page it lands on ("Saved"). Rails' rule —
   it is for exactly the next page, whichever renders it: the server takes it out of the session on
   first read (and seeds it for the browser); the browser shows it until the first navigation away. *)
(* Two slots, Rails' pair: the notice ([flash]: "Saved") and the alert ([alert]: what went wrong) — each
   its own session key on the server, its own seed key for the browser. *)
module Flash = struct
  let seed_key = "__fur_flash"
  let alert_seed_key = "__fur_alert"

  (* the server seam: take the named slot ("flash" | "alert") out of the request's session *)
  let provider : (string -> string option) ref = ref (fun _ -> None)
  let set_provider f = provider := f

  type slot = { session_key : string; seed : string; mutable kept : (string * string) option; mutable taken : bool }

  let slot session_key seed = { session_key; seed; kept = None; taken = false }

  let current s () =
    if !is_browser then begin
      if not s.taken then (
        s.taken <- true;
        match Data.take_seed s.seed with
        | Some m -> s.kept <- Some (m, Router.current_path (Router.current ()))
        | None -> ());
      match s.kept with
      | Some (m, at) -> if Router.current_path (Router.current ()) = at then Some m else (s.kept <- None; None)
      | None -> None
    end
    else
      match Hashtbl.find_opt (Data.seed_table ()) s.seed with
      | Some m -> Some m
      | None -> (
        match !provider s.session_key with
        | Some m -> Data.put_seed s.seed m; Some m
        | None -> None)

  let notice = slot "flash" seed_key
  let alert = slot "alert" alert_seed_key
end

let flash = Flash.current Flash.notice
let alert = Flash.current Flash.alert

(* ---- bare, ambient userland helpers (with -open Iso these need no prefix) ---- *)

(* typed in-app path (base auto-prefixed, route-checked); ext = outer reach *)
let p fmt = Router.path (Router.current ()) fmt
let ext fmt = Router.ext fmt
let href name args = Router.href (Router.current ()) name args
(* current route params of the active app *)
let param = Router.param
let param_or = Router.param_or
(* navigate the active app (client intercepts; pushState + re-render) *)
let navigate = Router.navigate
let sync_path = Router.sync_path
(* the routed outlet of the active app — place (outlet ()) in a layout *)
let outlet () = Router.outlet (Router.current ())
(* a matched page declaring itself a miss → a real 404 (a DB-backed detail page whose record is absent) *)
let not_found () = Router.mark_not_found ()

(* int-signal arithmetic sugar: count += 1 / count -= 1 *)
let ( += ) s n = update s (fun x -> x + n)
let ( -= ) s n = update s (fun x -> x - n)

(* ---- Doc: document-shell slots, so a template places (Doc.head ctx) etc. instead
   of threading raw head/data/body/script strings by hand. The SSR driver fills ctx. *)
(* ---- Islands: partial hydration for server-rendered pages. A page of a STATIC app (its document
   loads no app bundle) is plain HTML; only the islands on it hydrate — each on its own, from its own
   props. An island is a component that declares itself ([let island = Island.v __FILE__ codec view]);
   a page embeds it as [<Oracle.island deck=(d) />] (the ppx lowers that to [Island.render]). The server emits a <fennec-island> marker carrying the
   name + the props JSON (through the props model's own Sift codec — wire shape = model shape) around
   the SSR'd view, and notes that this render used an island; the islands bundle (generated from
   every island in web/components) hydrates each marker in place. A page with no island ships no JS. *)
module Island = struct
  type 'p t = { name : string; codec : 'p Sift.t; view : 'p -> vnode }
  type packed = Packed : 'p t -> packed

  (* [make] is the component's own [make (p : props) ()] (setup → render thunk); the island
     instantiates it exactly as JSX does — [comp ~cid (fun () -> make p ())] — so it is a real
     component instance with its own reactive scope, on the server and in the browser alike *)
  let v file codec make =
    (* the module name from __FILE__ — by hand, not via [Filename] (its init, and the Random it keeps,
       would be paid by every client bundle) *)
    let base = match String.rindex_opt file '/' with Some i -> String.sub file (i + 1) (String.length file - i - 1) | None -> file in
    let name = match String.index_opt base '.' with Some i -> String.sub base 0 i | None -> base in
    { name; codec; view = (fun p -> comp ~cid:("island:" ^ name) (fun () -> make p ())) }
  let plain file make = v file Sift.unit (fun () () -> make ())
  let name t = t.name
  let pack t = Packed t
  let bundle = "/_apps/fennec_islands/main.js"  (* staged with the app bundles; see route-gen *)

  (* per render: did any island render? (fiber-local on the server, like the Head registry) *)
  let used () = match Platform.slot_get "islands" with Some o -> (Obj.obj o : bool) | None -> false

  let view t = t.view
  let decode t json = Sift.decode_json t.codec json

  let render t p =
    Platform.slot_set "islands" (Obj.repr true);
    h "fennec-island"
      [ attr "data-island" t.name; attr "data-props" (Sift.encode_json t.codec p); attr "style" "display:contents" ]
      [ t.view p ]
end

module Doc = struct
  type ctx = { head : string; lang : string; data : string; body : string; styles : string; client_js : string; bundle : string; islands : bool }
  let head c = raw c.head                                   (* resolved <head> metadata *)
  let lang ?(default = "en") c = if c.lang = "" then default else c.lang (* the page's Head.lang *)
  let styles c = raw c.styles                               (* collected CSS *)
  let outlet c = raw c.body                                 (* the SSR'd app body *)
  let seed c rest = frag [ raw "<script>"; raw c.data; raw "</script>"; raw rest ]
  (* the page's JavaScript, whatever the page is: an inlined client (dev tooling), the app's bundle
     (a SPA — its hydration covers any island too), the islands bundle (a static page that rendered an
     island), or nothing at all *)
  let scripts c =
    if c.client_js <> "" then seed c (Printf.sprintf "<script>%s</script>" c.client_js)
    else if c.bundle <> "" then seed c (Printf.sprintf "<script src=\"%s\" defer></script>" c.bundle)
    else if c.islands then seed c (Printf.sprintf "<script src=\"%s\" defer></script>" Island.bundle)
    else raw ""
end

(* ---- a mounted app: base + its shell (root) + its router + its document shell.
   The generator emits one [mount list]; the client picks by location, the server by
   request path. The single declarative description of "what runs where". *)
type mount = {
  base : string;
  root : unit -> (unit -> vnode);   (* the app's layout/shell make *)
  router : Router.t;
  document : Doc.ctx -> vnode;       (* the app's chosen template *)
  app : string;                      (* its web/apps/<app> name — the bundle at /_apps/<app>/main.js *)
  static : bool;                     (* [let static = true]: no app bundle, islands only *)
}

(* the JavaScript a page of [m] boots: its app bundle, or none for a static app *)
let mount_bundle m = if m.static || m.app = "" then "" else "/_apps/" ^ m.app ^ "/main.js"

(* the app of a path: of those that it is below, the one with the longest base. The server asks with the path of the
   request, the browser with that of its address *)
let mount_of mounts path =
  let path = Paw_path.plain path in
  List.filter (fun m -> Paw_path.covers m.base path) mounts
  |> List.sort (fun a b -> compare (String.length b.base) (String.length a.base))
  |> function m :: _ -> Some m | [] -> None

(* ---- Reconcile: the create / hydrate / keyed-diff algorithm, parameterized over a
   DOM BACKEND. The browser instantiates it with js_of_ocaml; tests instantiate it
   with an in-memory fake — so the subtlest code (keyed reconciliation, hydration
   adoption + recovery) is unit-testable in milliseconds, and the algorithm itself is
   platform-agnostic. *)
module type BACKEND = sig
  type node
  val create_text : string -> node
  val create_element : string -> node
  (* an element in the SVG namespace ([<svg>] and everything drawn inside it): a DOM element made by the
     plain [create_element] would be an unknown HTML element that draws nothing *)
  val create_svg_element : string -> node
  (* do [node]'s children belong to the SVG namespace? (an SVG element other than [<foreignObject>],
     whose children are HTML again) — where a re-render that starts at an existing node learns it *)
  val svg_parent : node -> bool
  val get_text : node -> string
  val set_text : node -> string -> unit
  val get_attr : node -> string -> string option
  val set_attr : node -> string -> string -> unit
  val remove_attr : node -> string -> unit
  val set_prop : node -> string -> string -> unit   (* value/checked as live property *)
  val get_prop : node -> string -> string
  val append : node -> node -> unit                 (* parent child *)
  (* insert [child] before [ref] under [parent]; [ref = None] appends. The DOM insertBefore — the
     minimal-move primitive keyed reconciliation needs to reorder without re-appending every node. *)
  val insert_before : node -> node -> node option -> unit
  val remove : node -> node -> unit                 (* parent child *)
  val replace : node -> node -> node -> unit        (* parent new old *)
  val parent : node -> node option
  val listen : node -> string -> (unit -> unit) ref -> unit  (* attach a handler over the ref *)
  val child : node -> int -> node option            (* nth child (hydration) *)
  val first_child : node -> node option
  (* hydration validation: the kind of an adopted SSR node, so hydrate can detect SSR/CSR drift
     instead of blindly adopting the wrong node. [node_tag] is the element's tag name LOWERCASED
     ([Some "div"]), or [None] for a non-element (text/comment); [is_text] is true for a text node. *)
  val node_tag : node -> string option
  val is_text : node -> bool
end

(* Longest-increasing-subsequence mask for keyed reconciliation (the Vue3/Inferno trick). Given
   [old_idx], where [old_idx.(i)] is the previous position of the i-th new child (or [-1] for a
   freshly-created child that has no previous position), return a boolean array marking the indices
   that form a longest increasing run of the kept items' old positions. Those nodes are already in
   the correct relative order and can stay put; every other node is moved into place. O(n log n).
   [-1] entries are never part of the sequence (new nodes always need inserting). *)
let lis_mask (old_idx : int array) : bool array =
  let n = Array.length old_idx in
  let mask = Array.make n false in
  (* [tails.(len)] = index (into old_idx) of the smallest tail of an increasing subseq of length
     len+1; [prev] = predecessor links to reconstruct the chain. *)
  let tails = Array.make n 0 in
  let prev = Array.make n (-1) in
  let len = ref 0 in
  for i = 0 to n - 1 do
    if old_idx.(i) >= 0 then begin
      (* binary search for the first tail whose value >= old_idx.(i) (strictly-increasing LIS) *)
      let lo = ref 0 and hi = ref !len in
      while !lo < !hi do
        let mid = (!lo + !hi) / 2 in
        if old_idx.(tails.(mid)) < old_idx.(i) then lo := mid + 1 else hi := mid
      done;
      let pos = !lo in
      if pos > 0 then prev.(i) <- tails.(pos - 1);
      tails.(pos) <- i;
      if pos = !len then incr len
    end
  done;
  (* walk back from the last tail of the longest chain *)
  if !len > 0 then begin
    let k = ref tails.(!len - 1) in
    while !k >= 0 do mask.(!k) <- true; k := prev.(!k) done
  end;
  mask

module Reconcile (B : BACKEND) = struct
  type melem = { tag : string; key : string option; node : B.node;
                 mutable attrs : attr list; mutable children : mounted list;
                 handlers : (string, (unit -> unit) ref) Hashtbl.t }
  and mcomp = { mcid : string; mckey : string option; mutable msub : mounted;
                meff : reaction; cleanups : (unit -> unit) list ref;
                mfeed : (Obj.t -> unit) option   (* the props cell's setter, if [make] has props *) }
  and mounted = MText of B.node | MElem of melem | MComp of mcomp

  let rec mnode = function MText n -> n | MElem e -> e.node | MComp mc -> mnode mc.msub
  let ensure_handler handlers node ev f =
    match Hashtbl.find_opt handlers ev with
    | Some r -> r := f
    | None -> let r = ref f in Hashtbl.replace handlers ev r; B.listen node ev r
  let put_attr node handlers = function
    | Attr ("value", v) -> B.set_prop node "value" v
    | Attr ("checked", v) -> B.set_prop node "checked" v
    | Attr (k, v) -> B.set_attr node k v
    | Handler (ev, f) -> ensure_handler handlers node ev f
  let key_of_m = function MElem e -> e.key | MComp mc -> mc.mckey | _ -> None
  let key_of_v = function Elem { key; _ } -> key | Comp (_, { ckey; _ }) -> ckey | _ -> None
  let has_key v = key_of_v v <> None

  (* the namespace new elements are created in: inside an [<svg>] everything is SVG until a
     [<foreignObject>]. Creation is synchronous and depth-first (a component's first render included),
     so a dynamic flag carries it down; wherever creation starts from an EXISTING node — a component
     re-rendering, a replaced child, hydration recovery — the flag is re-read from that DOM parent. *)
  let in_svg = ref false
  let under parent f =
    let saved = !in_svg in
    in_svg := B.svg_parent parent;
    Fun.protect ~finally:(fun () -> in_svg := saved) f

  let rec create = function
    | Text s -> MText (B.create_text s)
    | Comp (_, c) -> mount_comp c
    | Fragment _ -> MText (B.create_text "")
    (* [Raw] is the SERVER-only escape hatch (to_html emits it verbatim). The client backend has no
       markup-injection op by design (XSS posture), so a Raw created client-side degrades to an INERT
       text node showing the markup source — visible and debuggable, never executed. *)
    | Raw (_, s) -> MText (B.create_text s)
    | Elem { tag; key; attrs; children; _ } ->
      let svg = !in_svg || tag = "svg" in
      let node = if svg then B.create_svg_element tag else B.create_element tag in
      let handlers = Hashtbl.create 4 in
      List.iter (put_attr node handlers) attrs;
      let saved = !in_svg in
      in_svg := svg && tag <> "foreignObject";
      let children =
        Fun.protect ~finally:(fun () -> in_svg := saved) (fun () ->
            List.map (fun ch -> let m = create ch in B.append node (mnode m); m) (flatten children))
      in
      MElem { tag; key; node; attrs; children; handlers }

  and instantiate ~first (c : comp) =
    let cleanups = ref [] in
    let current_cleanups = (rt ()).current_cleanups in
    let saved = !current_cleanups in
    current_cleanups := cleanups;
    (* the slot {!props} fills with this instance's props-cell setter (a [make] without props leaves
       it empty); same cid ⇒ same [make] ⇒ same props type, which is what makes the setter sound *)
    let slot = ref None in
    let saved_slot = !feed_slot in
    feed_slot := Some slot;
    let render = Fun.protect ~finally:(fun () -> feed_slot := saved_slot) c.setup in
    let sub = ref (`R (render, None)) in
    (* the enclosing mcomp, once built — the re-render effect must write the fresh mounted BACK into
       it (not only into [sub]): [mnode]/[unmount]/keyed moves all read [mcomp.msub], and a re-render
       whose root changes shape REPLACES the node, so a stale [msub] would point at detached DOM *)
    let mc_ref = ref None in
    let eff =
      mk_reaction (fun () -> match !sub with `R (render, m) ->
          let v = render () in
          let update nm =
            sub := `R (render, Some nm);
            match !mc_ref with Some mc -> mc.msub <- nm | None -> ()
          in
          (match m with
           | None -> update (first v)
           | Some old -> (match B.parent (mnode old) with
               | Some p -> update (under p (fun () -> reconcile ~parent:p old v))
               | None -> ())))
    in
    run_effect eff;
    current_cleanups := saved;
    let m = (match !sub with `R (_, Some m) -> m | _ -> failwith "comp produced nothing") in
    let mc = { mcid = c.cid; mckey = c.ckey; msub = m; meff = eff; cleanups; mfeed = !slot } in
    mc_ref := Some mc;
    MComp mc
  and mount_comp c = instantiate ~first:create c

  (* the adopted SSR node [dom] doesn't match what this vnode expects (SSR/CSR drift): build the
     node fresh and swap it in over the wrong one, so a [<div>] vnode never silently adopts a
     [<span>] and patches the wrong node. *)
  and hydrate_recover dom vnode =
    let m = match B.parent dom with Some p -> under p (fun () -> create vnode) | None -> create vnode in
    (match B.parent dom with Some p -> B.replace p (mnode m) dom | None -> ());
    m

  and hydrate dom = function
    | Text _ as v ->
      (* the adoptee must be a text node; a drifted element here would be patched as text *)
      if B.is_text dom then MText dom else hydrate_recover dom v
    | Comp (_, c) -> instantiate ~first:(fun v -> hydrate dom v) c
    | Fragment _ -> MText dom
    (* Raw was SSR-emitted verbatim — adopt whatever node it produced as-is (opaque, never patched) *)
    | Raw _ -> MText dom
    | (Elem { tag; key; attrs; children; _ }) as v ->
      (* tag must match; otherwise adopt-in-place would corrupt the tree on the first patch *)
      if B.node_tag dom <> Some (String.lowercase_ascii tag) then hydrate_recover dom v
      else begin
        let handlers = Hashtbl.create 4 in
        List.iter (function Handler (ev, f) -> ensure_handler handlers dom ev f | Attr _ -> ()) attrs;
        let children = List.mapi (fun i ch ->
          match B.child dom i with
          | Some d -> hydrate d ch
          | None -> let m = under dom (fun () -> create ch) in B.append dom (mnode m); m) (flatten children) in
        MElem { tag; key; node = dom; attrs; children; handlers }
      end

  and unmount = function
    | MComp mc -> List.iter (fun f -> f ()) !(mc.cleanups); dispose mc.meff; unmount mc.msub
    | MElem e -> List.iter unmount e.children
    | MText _ -> ()

  and patch_attrs e new_attrs =
    List.iter (function
      | Attr ("value", v) -> if B.get_prop e.node "value" <> v then B.set_prop e.node "value" v
      | Attr ("checked", v) -> B.set_prop e.node "checked" v
      | Attr (k, v) -> if B.get_attr e.node k <> Some v then B.set_attr e.node k v
      | Handler (ev, f) -> ensure_handler e.handlers e.node ev f) new_attrs;
    List.iter (function
      | Attr (k, _) when not (List.exists (function Attr (k2, _) -> k2 = k | _ -> false) new_attrs) ->
        (* [checked]/[value] are live DOM PROPERTIES, not plain attributes: removeAttribute never clears
           them, so a controlled checkbox toggled off (or an input cleared) via re-render would keep its old
           state. Set the property empty instead — [x.checked = ("" <> "")] = false, [x.value = ""]. *)
        if k = "checked" || k = "value" then B.set_prop e.node k "" else B.remove_attr e.node k
      | _ -> ()) e.attrs

  and reconcile ~parent m vnode : mounted =
    match m, vnode with
    | MText t, Text s -> (if B.get_text t <> s then B.set_text t s); m
    | MElem e, Elem { tag; attrs; children; _ } when e.tag = tag ->
      patch_attrs e attrs; e.attrs <- attrs;
      e.children <- reconcile_children ~parent:e.node e.children (flatten children); m
    | MComp mc, Comp (_, c) when mc.mcid = c.cid && mc.mckey = c.ckey ->
      (* kept: no second setup — but the parent re-described it, so feed it the new props *)
      (match mc.mfeed with
       | Some deliver ->
         let saved = !feeding in
         feeding := Some deliver;
         Fun.protect ~finally:(fun () -> feeding := saved) (fun () -> let (_ : unit -> vnode) = c.setup () in ())
       | None -> ());
      m
    | _ -> unmount m; let m' = under parent (fun () -> create vnode) in B.replace parent (mnode m') (mnode m); m'

  and reconcile_children ~parent olds news =
    under parent (fun () -> if List.exists has_key news then keyed ~parent olds news else positional ~parent olds news)
  and positional ~parent olds news = match olds, news with
    | o :: os, n :: ns -> let m = reconcile ~parent o n in m :: positional ~parent os ns
    | [], n :: ns -> let m = create n in B.append parent (mnode m); m :: positional ~parent [] ns
    | o :: os, [] -> unmount o; B.remove parent (mnode o); positional ~parent os []
    | [], [] -> []
  and keyed ~parent olds news =
    (* every child gets an identity: its own key, or — for an unkeyed sibling of keyed ones (a static
       sidebar beside a keyed panel) — its ordinal among the UNKEYED children, so it matches its old self
       positionally (React's implicit index key). A user key can't collide: the implicit one starts with
       a NUL. Without this an unkeyed child was re-created on every parent render and its old copy never
       removed — the DOM grew a duplicate per render. *)
    let identities key_of l =
      let u = ref 0 in
      List.map (fun x -> match key_of x with Some k -> k | None -> let i = !u in incr u; "\000" ^ string_of_int i) l
    in
    (* index olds by identity -> (mounted, old position) *)
    let map = Hashtbl.create 16 in
    List.iteri (fun i (k, m) -> Hashtbl.replace map k (m, i)) (List.combine (identities key_of_m olds) olds);
    let used = Hashtbl.create 16 in
    let ids = Array.of_list (identities key_of_v news) in
    let news = Array.of_list news in
    let n = Array.length news in
    let result = Array.make n (MText (B.create_text "")) in
    let old_idx = Array.make n (-1) in     (* previous position of each new child, -1 if fresh *)
    Array.iteri (fun i vn ->
        let k = ids.(i) in
        match Hashtbl.find_opt map k with
        | Some (m, oi) when not (Hashtbl.mem used k) ->
          Hashtbl.replace used k ();
          result.(i) <- reconcile ~parent m vn;
          old_idx.(i) <- oi
        | _ -> result.(i) <- create vn (* fresh: old_idx stays -1 *)) news;
    (* remove the olds that no longer appear *)
    List.iter2 (fun k m -> if not (Hashtbl.mem used k) then begin unmount m; B.remove parent (mnode m) end)
      (identities key_of_m olds) olds;
    (* place into final order with MINIMAL moves: nodes whose old positions already form an
       increasing run (the LIS) are in correct relative order and stay put; everything else —
       fresh nodes and out-of-order kept nodes — is inserted before its right neighbour. Right to
       left so the reference node [result.(i+1)] is already in its final position. *)
    let stay = lis_mask old_idx in
    for i = n - 1 downto 0 do
      if not (i >= 0 && old_idx.(i) >= 0 && stay.(i)) then begin
        let ref_node = if i + 1 < n then Some (mnode result.(i + 1)) else None in
        B.insert_before parent (mnode result.(i)) ref_node
      end
    done;
    Array.to_list result

  (* hydrate or render under [container]: first run adopts the SSR root, later runs diff.
     Returns a disposer that stops the root render effect (so it never re-runs on a later
     signal write) AND unmounts the whole tree — running every component's cleanups + the
     nested effect disposals. Idempotent. [mount_root] is this with the handle dropped, so
     its public type is unchanged; an embedder that owns a sub-tree's lifetime calls
     [mount_root_disposable] and disposes on teardown. *)
  let mount_root_disposable container (render : unit -> vnode) =
    let mounted = ref None in
    let eff = mk_reaction (fun () ->
        let vnode = render () in
        match !mounted with
        | None -> (match B.first_child container with
            | Some first -> mounted := Some (hydrate first vnode)
            | None -> let m = create vnode in B.append container (mnode m); mounted := Some m)
        | Some m -> mounted := Some (reconcile ~parent:container m vnode)) in
    run_effect eff;
    fun () ->
      dispose eff;
      (match !mounted with Some m -> unmount m | None -> ());
      mounted := None
  let mount_root container render = ignore (mount_root_disposable container render : unit -> unit)
end

(* ──── signals ──── *)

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

(* ──── matcher ──── *)

let%test "root" =
  Matcher.match_one ~pattern:"/" "/" = Some []

let%test "exact" =
  Matcher.match_one ~pattern:"/about" "/about" = Some []

let%test "named param" =
  Matcher.match_one ~pattern:"/users/:id" "/users/42" = Some [("id","42")]

let%test "two params" =
  Matcher.match_one ~pattern:"/p/:a/:b" "/p/x/y" = Some [("a","x");("b","y")]

let%test "catch-all" =
  Matcher.match_one ~pattern:"/files/*" "/files/a/b" = Some [("*","a/b")]

let%test "no match (len)" =
  Matcher.match_one ~pattern:"/users/:id" "/users" = None

let%test "no match (lit)" =
  Matcher.match_one ~pattern:"/a" "/b" = None

let%test "trailing slash normalizes" =
  Matcher.match_one ~pattern:"/about" "/about/" = Some []

let%test "find first-match" =
  let table = [("/", `Home); ("/products", `List); ("/products/:id", `Show)] in
  Matcher.find table "/products" = Some (`List, [])

let%test "find param" =
  let table = [("/", `Home); ("/products", `List); ("/products/:id", `Show)] in
  Matcher.find table "/products/7" = Some (`Show, [("id","7")])

let%test "param accessor" =
  Matcher.param [("id","7")] "id" = Some "7"

(* the documented invariant for ANY path: splitting yields only non-empty segments (so leading,
   trailing, and doubled slashes never produce an empty segment that would corrupt matching). *)
(* a table, not a let%prop: fur's core ships to the browser, and the property runtime's qcheck-core
   drags unix.cma (force-linked) into every client bundle *)
let%test "segments are always non-empty" =
  List.for_all
    (fun path -> List.for_all (fun seg -> seg <> "") (Matcher.segments path))
    [ ""; "/"; "//"; "///"; "a"; "/a"; "a/"; "/a/"; "//a//b//"; "/a/b/c"; "?"; "/?x=1"; "/a?b"; "/#f"; "/a/#/b"; " "; "/ /"; "/é/日本" ]

(* ──── head merge ──── *)

let%test_unit "title last wins" =
  let r = Head.resolve [ (0, [Head.Tag.title "A"; Head.Tag.meta ~name:"description" "old"]);
                          (1, [Head.Tag.title "B"; Head.Tag.meta ~name:"description" "new"; Head.Tag.meta ~property:"og:x" "y"]) ] in
  Hunt_unit.check "title last wins"
    (List.exists (function Head.Title "B" -> true | _ -> false) r)

let%test_unit "stale title dropped" =
  let r = Head.resolve [ (0, [Head.Tag.title "A"]); (1, [Head.Tag.title "B"]) ] in
  Hunt_unit.check "stale title dropped"
    (not (List.exists (function Head.Title "A" -> true | _ -> false) r))

let%test_unit "meta deduped by name (last)" =
  let r = Head.resolve [ (0, [Head.Tag.meta ~name:"description" "old"]);
                          (1, [Head.Tag.meta ~name:"description" "new"]) ] in
  Hunt_unit.check "meta deduped by name (last)"
    (List.exists (function Head.Meta a -> List.assoc_opt "content" a = Some "new" | _ -> false) r)

let%test_unit "non-conflicting kept" =
  let r = Head.resolve [ (0, [Head.Tag.title "A"]);
                          (1, [Head.Tag.meta ~property:"og:x" "y"]) ] in
  Hunt_unit.check "non-conflicting kept"
    (List.exists (function Head.Meta a -> List.assoc_opt "property" a = Some "og:x" | _ -> false) r)

let%test "alternates sharing a URL stay distinct by hreflang; a link re-registered still dedupes" =
  let alt l = Head.Tag.link ~rel:"alternate" ~attrs:[ ("hreflang", l) ] "https://x.example/en/about" in
  let r = Head.resolve [ (0, [ alt "en"; alt "x-default"; alt "de" ]); (1, [ alt "en" ]) ] in
  List.length r = 3
  && Head.tag_key (Head.Tag.link ~rel:"canonical" "/a") = "link:canonical:/a"

let%test_unit "tag_key title" =
  Hunt_unit.check_eq "tag_key title"
    ~expected:"title" ~got:(Head.tag_key (Head.Tag.title "z"))

(* pinned: these exact keys are what the SSR head carries and the browser recomputes (the jsoo side
   was checked against node once; a change here is a change to every rendered page's data-fh) *)
let%test "head fingerprints are pinned (a change re-keys every rendered head)" =
  Head.tag_key (Head.Tag.json_ld (Bson.doc [ ("@type", Bson.str "Thing") ])) = "jsonld:" ^ Head.fingerprint {|{"@type":"Thing"}|}
  && String.length (Head.fingerprint "x") = 16
  && Head.fingerprint "<script>a</script>" <> Head.fingerprint "<script>b</script>"

let%test "JSON-LD is encoded by the framework: ordered keys, escaped strings, never an early </script>" =
  match Head.Tag.json_ld (Bson.doc [ ("@type", Bson.str "Product"); ("name", Bson.str {|Say "hi" </script><b>|}); ("n", Bson.int 3) ]) with
  | Head.Json_ld j -> j = {|{"@type":"Product","name":"Say \"hi\" \u003c/script>\u003cb>","n":3}|}
  | _ -> false

let%test_unit "tag_key meta" =
  Hunt_unit.check_eq "tag_key meta"
    ~expected:"meta:description" ~got:(Head.tag_key (Head.Tag.meta ~name:"description" "z"))

(* ──── SSR (to_html) ──── *)

let%test_unit "escape text" =
  Hunt_unit.check_eq "escape text"
    ~expected:"&lt;a&amp;&quot;b&gt;" ~got:(to_html (text "<a&\"b>"))

let%test_unit "attr escape" =
  Hunt_unit.check_eq "attr escape"
    ~expected:{|<div class="x"></div>|} ~got:(to_html (h "div" [attr "class" "x"] []))

let%test_unit "void self-close" =
  Hunt_unit.check_eq "void self-close"
    ~expected:"<input/>" ~got:(to_html (h "input" [] []))

let%test_unit "handlers omitted in ssr" =
  Hunt_unit.check_eq "handlers omitted in ssr"
    ~expected:"<button>go</button>" ~got:(to_html (h "button" [on "click" (fun () -> ())] [text "go"]))

let%test_unit "fragment concats" =
  Hunt_unit.check_eq "fragment concats"
    ~expected:"ab" ~got:(to_html (frag [text "a"; text "b"]))

(* what is no child is refused, whatever it looks like in memory *)
type a_fox = { name : string; age : int } [@@warning "-69"]
type looks_like = L0 of int | L1 of string | L2 of string * int * int * int | L3 of string list | L4 of a_fox

let%test_unit "a child that is no text, number or markup is refused, and says what it is" =
  let refused what x =
    match node x with
    | v -> Hunt_unit.fail ("it became " ^ to_html v)
    | exception Invalid_argument why -> Hunt_unit.check ("it says: " ^ what) (Hunt_unit.contains why what)
  in
  refused "a record" { name = "vixen"; age = 3 };
  refused "a record" ("den", 4, 2);
  refused "a record" [| 1; 2 |];
  refused "a record" ([||] : int array);
  refused "a record" (L1 "<script>");
  refused "a record" (L2 ("b", 0, 0, 0));
  refused "a record" (L3 [ "b" ]);
  refused "a record" (L4 { name = ""; age = 0 });
  refused "a Some" (Some 3);
  refused "a Some" (Some { name = "vixen"; age = 3 });
  refused "a Some" (L0 1);
  refused "a function" (fun x -> x + 1);
  refused "an int64" 3L;
  refused "a record" [ { name = "vixen"; age = 3 } ]

let%test_unit "a list of texts, numbers and markup is a child" =
  Hunt_unit.check_eq "numbers" ~expected:"12" ~got:(to_html (node [ 1; 2 ]));
  Hunt_unit.check_eq "texts, escaped" ~expected:"a&lt;" ~got:(to_html (node [ "a"; "<" ]));
  Hunt_unit.check_eq "lists in it" ~expected:"abc" ~got:(to_html (node [ [ text "a" ]; [ text "b"; text "c" ] ]));
  let all = [ text "a"; h "b" [] [] ] in
  Hunt_unit.check "nothing is copied" (match node all with Fragment (_, l) -> l == all | _ -> false)

let%test "a number as markup has it" =
  List.map number_text [ 3.; -0.; 1e9; 123456789012.; -4. ] = [ "3"; "0"; "1000000000"; "123456789012"; "-4" ]
  && List.for_all (fun f -> number_text f = Printf.sprintf "%.12g" f) [ 2.5; 0.05; -0.007; 19.99; 0.1 +. 0.2; 999999.999; 1234567.125; 1. /. 3.; 1e-9; -12.34 ]

let%test "an int, too" = List.for_all (fun n -> int_text n = string_of_int n) [ 0; 9; 10; 99; 100; 12345; -1; -120; max_int; min_int ]

let%test "a number has the digits that printf gives it" =
  List.for_all (fun i -> let f = float ((i * 7919) - 40_000_000) /. 1000. in f = 0. || number_text f = Printf.sprintf "%.12g" f) (List.init 10_000 Fun.id)

let%test_unit "node coerces a vnode list to one fragment (the head-share footgun, closed)" =
  Hunt_unit.check_eq "node list -> fragment"
    ~expected:"ab" ~got:(to_html (node [ text "a"; text "b" ]))

let%test_unit "node passes a single vnode through, still coerces scalars to text" =
  Hunt_unit.check_eq "node vnode passthrough" ~expected:"<x>" ~got:(to_html (node (raw "<x>")));
  Hunt_unit.check_eq "node int" ~expected:"7" ~got:(to_html (node 7));
  Hunt_unit.check_eq "node string" ~expected:"hi" ~got:(to_html (node "hi"))

let%test_unit "adjacent text coalesces" =
  Hunt_unit.check_eq "adjacent text coalesces"
    ~expected:"<p>xy</p>" ~got:(to_html (h "p" [] [text "x"; text "y"]))

let%test_unit "raw passthrough" =
  Hunt_unit.check_eq "raw passthrough"
    ~expected:"<x>" ~got:(to_html (raw "<x>"))

let%test_unit "doctype" =
  Hunt_unit.check_eq "doctype"
    ~expected:"<!doctype" ~got:(String.sub (document (h "html" [] [])) 0 9)

(* ──── data resources ──── *)

let%test_unit "seeded resource is ready value" =
  Data.clear_seed ();
  Data.put_seed "k" "v";
  let hit = Data.string "k" ~fallback:"f" () in
  Hunt_unit.check_eq "seeded resource is ready value"
    ~expected:"v" ~got:(Data.value hit)

let%test_unit "seeded not loading" =
  Data.clear_seed ();
  Data.put_seed "k" "v";
  let hit = Data.string "k" ~fallback:"f" () in
  Hunt_unit.check "seeded not loading" (not (Data.loading hit))

let%test_unit "miss shows fallback" =
  Data.clear_seed ();
  Data.set_source (fun _ _ -> ());
  let miss = Data.string "absent" ~fallback:"f" () in
  Hunt_unit.check_eq "miss shows fallback"
    ~expected:"f" ~got:(Data.value miss)

let%test_unit "miss is loading" =
  Data.clear_seed ();
  Data.set_source (fun _ _ -> ());
  let miss = Data.string "absent" ~fallback:"f" () in
  Hunt_unit.check "miss is loading" (Data.loading miss)

(* Data.model: a typed resource round-trips the SAME codec through the seed (what Sift.encode_json
   put in on the server, Sift.decode_json reads back on the client). *)
type model_demo = { who : string; count : int }

let model_demo_codec =
  Sift.(
    seal
      (record (fun who count -> { who; count })
      |> field (req "who" (non_empty string)) (fun t -> t.who)
      |> field (req "count" (min_i 0 int)) (fun t -> t.count)))

let model_demo_fallback = { who = "?"; count = 0 }

let%test_unit "Data.model decodes a typed seed via the codec (server encode -> client decode)" =
  Data.clear_seed ();
  (* exactly what the server's [Sift.encode_json codec v] emits into the seed *)
  Data.put_seed "/api/demo" (Sift.encode_json model_demo_codec { who = "Ada"; count = 7 });
  let r = Data.model model_demo_codec "/api/demo" ~fallback:model_demo_fallback () in
  let v = Data.value r in
  Hunt_unit.check "typed seed round-trips" (v.who = "Ada" && v.count = 7);
  Hunt_unit.check "typed seed is not loading" (not (Data.loading r))

let%test_unit "Data.model falls back on a malformed / invalid payload (never crashes the UI)" =
  Data.clear_seed ();
  (* count = -1 violates [min_i 0] -> decode errors -> the resource yields the fallback, not an exn *)
  Data.put_seed "/api/demo" {|{"who":"Ada","count":-1}|};
  let r = Data.model model_demo_codec "/api/demo" ~fallback:model_demo_fallback () in
  Hunt_unit.check "invalid payload -> fallback" (Data.value r = model_demo_fallback)

let%test_unit "what a component has come by belongs to its render, and nobody else gets at it" =
  let render who =
    let text = Data.local "who" ~fallback:"…" (Data.Server_only.fn (fun () -> who)) in
    let card = Data.model_local model_demo_codec "a card" ~fallback:model_demo_fallback (Data.Server_only.fn (fun () -> { who; count = 7 })) in
    (text, card)
  in
  let key name = Option.get (snd (Data.asked ("/?fennec-data=" ^ Url.encode name))) in
  Data.with_context (fun () ->
      let text, card = render "Ada" in
      Hunt_unit.check "the fallback at first" (Data.value text = "…" && Data.value card = model_demo_fallback);
      Data.with_context (fun () ->
          ignore (render "Bob");
          Hunt_unit.check "each has their own" (Data.fetch (key "who") = Some (`Text "Bob")));
      Hunt_unit.check "also afterwards" (Data.fetch (key "who") = Some (`Text "Ada"));
      Hunt_unit.check "one that nobody has" (Data.fetch (key "whose") = None);
      Hunt_unit.check "a model is JSON" (match Data.fetch (key "a card") with Some (`Json _) -> true | _ -> false);
      let text, card = render "Eve" in
      Hunt_unit.check "it is fetched once for a page" (Data.value text = "Ada" && Data.value card = { who = "Ada"; count = 7 }));
  ignore (render "Mallory");
  Hunt_unit.check "nothing is left, and nothing is kept outside of a render" (Data.fetch (key "who") = None)

let%test "a page that is asked for one of its values: which one, and the address it has without that" =
  Data.asked "/foxes?page=2&fennec-data=a%20card&sort=age" = ("/foxes?page=2&sort=age", Some (Data.local_key "a card"))
  && Data.asked "/foxes?fennec-data=who" = ("/foxes", Some (Data.local_key "who"))
  && Data.asked "/?fennec-data=%7E%77ho&fennec-data=whose" = ("/", Some (Data.local_key "~who"))
  && Data.asked "/foxes?q=what?&x=fennec-data=who" = ("/foxes?q=what?&x=fennec-data=who", None)
  && Data.asked "/foxes" = ("/foxes", None)

let%test_unit "to_script assigns global" =
  Data.clear_seed (); Data.put_seed "u" "ok";
  let s = Data.to_script () in
  Hunt_unit.check "to_script assigns global"
    (Hunt_unit.contains s "window.__FUR_DATA__={")

let%test_unit "to_script contains pair" =
  Data.clear_seed (); Data.put_seed "u" "ok";
  let s = Data.to_script () in
  Hunt_unit.check "to_script contains pair"
    (Hunt_unit.contains s "\"u\":\"ok\"")

let%test "to_script: a value cannot end the <script>, nor its own string" =
  Data.clear_seed (); Data.put_seed "u" "</script>\n\"é\\\r";
  Data.to_script () = {|window.__FUR_DATA__={"u":"\u003c/script>\n\"é\\\r"}|}

(* ──── router ──── *)

let%test_unit "relativize strips base" =
  Hunt_unit.check_eq "relativize strips base"
    ~expected:"/products" ~got:(Router.relativize "/shop" "/shop/products")

let%test_unit "relativize base->root" =
  Hunt_unit.check_eq "relativize base->root"
    ~expected:"/" ~got:(Router.relativize "/shop" "/shop")

let%test_unit "absolutize prefixes" =
  Hunt_unit.check_eq "absolutize prefixes"
    ~expected:"/shop/products" ~got:(Router.absolutize "/shop" "/products")

let%test_unit "absolutize root->base" =
  Hunt_unit.check_eq "absolutize root->base"
    ~expected:"/shop" ~got:(Router.absolutize "/shop" "/")

let%test "relativize: a base ends where a name does" =
  Router.relativize "/admin" "/administrator" = "/administrator"

let%test "a page is the same one however its path is written, and what it reads of it, too" =
  let dummy _ = fun () -> text "" in
  let shop = Router.make ~base:"/shop" () |> Router.page "/" dummy |> Router.page "/products/:id" dummy in
  Router.activate shop;
  let mount base router = { base; root = (fun () () -> text ""); router; document = (fun _ -> text ""); app = base; static = false } in
  let mounts = [ mount "" (Router.make ()); mount "/shop" shop ] in
  let base_of path = Option.map (fun m -> m.base) (mount_of mounts path) in
  List.for_all
    (fun path ->
      Router.set_path shop (path ^ "?page=2");
      Router.current_path shop = "/products/7" && query "page" = Some "2" && base_of path = Some "/shop")
    [ "/shop/products/7"; "//shop/products/7"; "/shop/./products//7/"; "/x/../%73hop/products/%37" ]
  && base_of "/shop" = Some "/shop" && base_of "/shop/" = Some "/shop" && base_of "/shopping" = Some "" && base_of "/shop%2Fproducts" = Some ""

let%test_unit "root base passthrough" =
  Hunt_unit.check_eq "root base passthrough"
    ~expected:"/x" ~got:(Router.relativize "" "/x")

let%test_unit "reverse build" =
  let dummy _ = fun () -> text "" in
  let t = Router.make ~base:"/shop" ()
          |> Router.page ~name:"product" "/products/:id" dummy
          |> Router.page ~name:"home" "/" dummy in
  Hunt_unit.check_eq "reverse build"
    ~expected:"/products/7" ~got:(Router.build t "product" [("id","7")])

let%test_unit "href base-prefixed" =
  let dummy _ = fun () -> text "" in
  let t = Router.make ~base:"/shop" ()
          |> Router.page ~name:"product" "/products/:id" dummy
          |> Router.page ~name:"home" "/" dummy in
  Hunt_unit.check_eq "href base-prefixed"
    ~expected:"/shop/products/7" ~got:(Router.href t "product" [("id","7")])

let%test_unit "typed path" =
  let dummy _ = fun () -> text "" in
  let t = Router.make ~base:"/shop" ()
          |> Router.page ~name:"product" "/products/:id" dummy
          |> Router.page ~name:"home" "/" dummy in
  Router.activate t;
  Hunt_unit.check_eq "typed path"
    ~expected:"/shop/products/7" ~got:(Router.path t "/products/%d" 7)

let%test_unit "a link is read as what it was made of" =
  let page hole = fun () -> fun () -> text (Option.value (param hole) ~default:"-") in
  let t =
    Router.make ~base:"/shop" () |> Router.page "/" (page "") |> Router.page ~name:"tag" "/tags/:tag" (page "tag")
    |> Router.page ~name:"docs" "/docs/*" (page "*")
  in
  Router.activate t;
  let page_at link = Router.set_path t link; to_html (Router.outlet t) in
  let there what link expected shown =
    Hunt_unit.check_eq what ~show:Fun.id ~expected ~got:link;
    Hunt_unit.check_eq (what ^ ", its page") ~show:Fun.id ~expected:(to_html (text shown)) ~got:(page_at link);
    Hunt_unit.check (what ^ ", where one is") (pathname () = link)
  in
  there "a name" (href "tag" [ ("tag", "AC/DC") ]) "/shop/tags/AC%2FDC" "AC/DC";
  there "the same by a format" (p "/tags/%s" "AC/DC") "/shop/tags/AC%2FDC" "AC/DC";
  there "the same of a file" (Router.at "/shop" "/tags/:tag" [ ("tag", "AC/DC") ]) "/shop/tags/AC%2FDC" "AC/DC";
  there "letters" (p "/tags/%s" "gr\195\188n & it's 50%?") "/shop/tags/gr%C3%BCn%20&%20it's%2050%25%3F" "gr\195\188n & it's 50%?";
  there "a part of a name" (p "/tags/no-%d" 7) "/shop/tags/no-7" "no-7";
  there "a rest" (p "/docs/%s" "a/b c") "/shop/docs/a/b%20c" "a/b c";
  there "the same rest" (href "docs" [ ("*", "a/b c") ]) "/shop/docs/a/b%20c" "a/b c";
  Hunt_unit.check_eq "a query" ~show:Fun.id ~expected:"/shop/tags/x?q=a%26b#top" ~got:(p "/tags/%s?q=%s#top" "x" "a&b");
  Hunt_unit.check_eq "a value that no path has is no mistake of the link" ~show:Fun.id ~expected:"/shop/tags" ~got:(p "/tags/%s" "");
  Hunt_unit.check "a typo is one" (match p "/tgas/%s" "x" with _ -> false | exception Failure why -> Hunt_unit.contains why "/tgas/x");
  ignore (page_at "/shop/nowhere/a%20b");
  Hunt_unit.check_eq "what no page takes" ~expected:(Some "nowhere/a b") ~got:(param "*")

let%test "an app handles only its own routes: a server page on the same host is a full load" =
  let dummy _ = fun () -> text "" in
  let root = Router.make () |> Router.page "/p/:pack" dummy |> Router.page "/p/:pack/b/:board" dummy
             |> Router.page "/docs/*" dummy in
  let shop = Router.make ~base:"/shop" () |> Router.page "/" dummy |> Router.page "/products/:id" dummy in
  Router.handles root "/p/sand" && Router.handles root "/p/sand/b/7?card=3#top" && Router.handles root "/docs/a/b"
  && (not (Router.handles root "/p/sand/settings")) && (not (Router.handles root "/logout"))
  && Router.handles shop "/shop" && Router.handles shop "/shop/products/7"
  && (not (Router.handles shop "/shop/cart"))
  && Router.handles shop "/shop/" && (not (Router.handles root "//p/sand")) && not (Router.handles root "https://p/sand")
  (* only paths under the app's base: "/new" is not the tool's "/:pack" *)
  && (let tool = Router.make ~base:"/p" () |> Router.page "/:pack" dummy in
      Router.handles tool "/p/sand" && (not (Router.handles tool "/new")) && not (Router.handles tool "/px/sand"))

let%test_unit "ext raw" =
  Hunt_unit.check_eq "ext raw"
    ~expected:"/admin/3" ~got:(Router.ext "/admin/%d" 3)

(* ──── reconcile (fake backend) ──── *)

module Fake = struct
  (* [tag = None] models a text node, [Some t] an element — so the fake backend can answer the
     hydration-validation queries ([node_tag]/[is_text]) the way the real DOM does. *)
  type node = { mutable text : string; mutable attrs : (string * string) list;
                mutable kids : node list; mutable par : node option; tag : string option; svg : bool }
  let mk () = { text = ""; attrs = []; kids = []; par = None; tag = None; svg = false }
  let create_text s = let n = mk () in n.text <- s; n
  let create_element t = { (mk ()) with tag = Some t }
  let create_svg_element t = { (mk ()) with tag = Some t; svg = true }
  let svg_parent n = n.svg && n.tag <> Some "foreignObject"
  let get_text n = n.text
  let set_text n s = n.text <- s
  let get_attr n k = List.assoc_opt k n.attrs
  let set_attr n k v = n.attrs <- (k, v) :: List.remove_assoc k n.attrs
  let remove_attr n k = n.attrs <- List.remove_assoc k n.attrs
  let set_prop n k v = set_attr n k v
  let get_prop n k = Option.value ~default:"" (get_attr n k)
  let detach c = match c.par with Some p -> p.kids <- List.filter (fun x -> x != c) p.kids; c.par <- None | None -> ()
  (* test instrumentation: count true MOVES (repositioning a node already under [p]) separately
     from fresh inserts, so a test can assert keyed reconciliation moves only displaced rows.
     [already_under p c] uses physical node equality — NOT [c.par == Some p], which would compare
     freshly-boxed options and never match. *)
  let moves = ref 0
  let reset_moves () = moves := 0
  let already_under p c = match c.par with Some par -> par == p | None -> false
  let append p c = (if already_under p c then incr moves); detach c; p.kids <- p.kids @ [ c ]; c.par <- Some p
  let insert_before p c r =
    if already_under p c then incr moves;
    detach c;
    (match r with
     | None -> p.kids <- p.kids @ [ c ]
     | Some r ->
       p.kids <- List.concat_map (fun x -> if x == r then [ c; r ] else [ x ]) p.kids);
    c.par <- Some p
  let remove _ c = detach c
  let replace p nw od = detach nw;
    p.kids <- List.concat_map (fun x -> if x == od then [ nw ] else [ x ]) p.kids;
    nw.par <- Some p; od.par <- None
  let parent n = n.par
  let listen _ _ _ = ()
  let child n i = List.nth_opt n.kids i
  let first_child n = match n.kids with x :: _ -> Some x | [] -> None
  let node_tag n = Option.map String.lowercase_ascii n.tag
  let is_text n = n.tag = None
end

module D = Reconcile (Fake)

let texts_ ul = String.concat "," (List.map (fun li -> match li.Fake.kids with t :: _ -> t.Fake.text | [] -> "") ul.Fake.kids)

let%test_unit "keyed initial" =
  let model = signal [ 1; 2; 3 ] in
  let render () = h "ul" [] (each (get model) (fun i -> h ~key:(string_of_int i) "li" [] [ text (string_of_int i) ])) in
  let root = Fake.create_element "" in
  let _ = D.mount_root root render in
  let ul () = List.hd root.Fake.kids in
  Hunt_unit.check_eq "keyed initial" ~expected:"1,2,3" ~got:(texts_ (ul ()))

let%test "svg: everything inside <svg> is created in the SVG namespace, HTML again inside <foreignObject>" =
  let root = Fake.create_element "" in
  let render () =
    h "div" []
      [ h "svg" [ attr "viewBox" "0 0 10 10" ]
          [ h "g" [] [ h "rect" [ attr "width" "4" ] [] ];
            h "foreignObject" [] [ h "p" [] [ text "label" ] ] ];
        h "p" [] [ text "after" ] ]
  in
  let _ = D.mount_root root render in
  let div = List.hd root.Fake.kids in
  match div.Fake.kids with
  | [ svg; after ] -> (
    match svg.Fake.kids with
    | [ g; fo ] ->
      svg.Fake.svg && g.Fake.svg && (List.hd g.Fake.kids).Fake.svg && fo.Fake.svg
      && (not (List.hd fo.Fake.kids).Fake.svg) && (not div.Fake.svg) && not after.Fake.svg
    | _ -> false)
  | _ -> false

let%test "svg: a bar added by a re-render — inside a component — is still SVG" =
  let bars = signal [ 1 ] in
  let bar_comp n = comp ~cid:"bar" ~key:(string_of_int n) (fun () () -> h "rect" [ attr "height" (string_of_int n) ] []) in
  let chart = comp ~cid:"chart" (fun () () -> h "svg" [] (List.map bar_comp (get bars))) in
  let root = Fake.create_element "" in
  let _ = D.mount_root root (fun () -> h "div" [] [ chart ]) in
  flush_sync (fun () -> set bars [ 1; 2; 3 ]);
  let svg = List.hd (List.hd root.Fake.kids).Fake.kids in
  List.length svg.Fake.kids = 3 && List.for_all (fun (r : Fake.node) -> r.Fake.svg && r.Fake.tag = Some "rect") svg.Fake.kids

let%test_unit "keyed reorder" =
  let model = signal [ 1; 2; 3 ] in
  let render () = h "ul" [] (each (get model) (fun i -> h ~key:(string_of_int i) "li" [] [ text (string_of_int i) ])) in
  let root = Fake.create_element "" in
  let _ = D.mount_root root render in
  set model [ 3; 1; 2 ];
  Hunt_unit.check_eq "keyed reorder" ~expected:"3,1,2" ~got:(texts_ (List.hd root.Fake.kids))

let%test_unit "keyed remove" =
  let model = signal [ 1; 2; 3 ] in
  let render () = h "ul" [] (each (get model) (fun i -> h ~key:(string_of_int i) "li" [] [ text (string_of_int i) ])) in
  let root = Fake.create_element "" in
  let _ = D.mount_root root render in
  set model [ 3; 1; 2 ]; set model [ 3; 2 ];
  Hunt_unit.check_eq "keyed remove" ~expected:"3,2" ~got:(texts_ (List.hd root.Fake.kids))

let%test_unit "keyed add" =
  let model = signal [ 1; 2; 3 ] in
  let render () = h "ul" [] (each (get model) (fun i -> h ~key:(string_of_int i) "li" [] [ text (string_of_int i) ])) in
  let root = Fake.create_element "" in
  let _ = D.mount_root root render in
  set model [ 3; 1; 2 ]; set model [ 3; 2 ]; set model [ 3; 2; 4 ];
  Hunt_unit.check_eq "keyed add" ~expected:"3,2,4" ~got:(texts_ (List.hd root.Fake.kids))

let%test "no orphans after diff" =
  let model = signal [ 1; 2; 3 ] in
  let render () = h "ul" [] (each (get model) (fun i -> h ~key:(string_of_int i) "li" [] [ text (string_of_int i) ])) in
  let root = Fake.create_element "" in
  let _ = D.mount_root root render in
  set model [ 3; 1; 2 ]; set model [ 3; 2 ]; set model [ 3; 2; 4 ];
  List.length (List.hd root.Fake.kids).Fake.kids = 3

(* an UNKEYED sibling of a keyed child (a sidebar beside a keyed room panel) keeps its one mounted
   self across parent re-renders — it used to be re-created each render with the old copy left in
   the DOM, growing a duplicate per render — and its setup runs once *)
let%test "an unkeyed sibling of a keyed child is patched in place, never duplicated" =
  let room = signal "a" and tick = signal 0 in
  let setups = ref 0 in
  let side = comp ~cid:"side" (fun () -> incr setups; fun () -> h "nav" [] [ text "side" ]) in
  let render () =
    ignore (get tick);
    let r = get room in
    h "div" [] [ side; h "p" [] [ text "static" ]; h ~key:r "section" [] [ text r ] ]
  in
  let root = Fake.create_element "" in
  let _ = D.mount_root root render in
  set tick 1; set tick 2; set room "b"; set tick 3;
  let div = List.hd root.Fake.kids in
  List.length div.Fake.kids = 3 && !setups = 1
  && List.map (fun k -> k.Fake.tag) div.Fake.kids = [ Some "nav"; Some "p"; Some "section" ]
  && texts_ div = "side,static,b"

(* the STALE-msub regression: a component's re-render can REPLACE its root node (a Text -> Elem
   shape change goes through reconcile's swap arm); the enclosing mcomp.msub must track that, because
   the PARENT later locates the comp by [mnode] (= msub). Pre-fix, msub kept the ORIGINAL node, so
   replacing the comp after a shape-swap targeted detached DOM and corrupted the parent's children. *)
let%test "a comp whose root changed shape is still replaceable by its parent (msub tracks re-renders)" =
  let flip = signal false in
  let show = signal true in
  let inner = comp ~cid:"shape" (fun () -> fun () -> if get flip then h "span" [] [ text "b" ] else text "a") in
  let render () = h "div" [] [ (if get show then inner else text "z") ] in
  let root = Fake.create_element "" in
  let _ = D.mount_root root render in
  set flip true (* the comp's own effect swaps its root Text -> Elem (span) *);
  set show false (* the parent replaces the comp — must target the CURRENT node, not the stale one *);
  let div = List.hd root.Fake.kids in
  match div.Fake.kids with [ only ] -> only.Fake.tag = None && only.Fake.text = "z" | _ -> false

(* ──── keyed MINIMAL moves (the append-storm fix) ──── *)

(* a keyed list renderer + a model signal, with a helper that re-renders and reports how many
   already-attached nodes were repositioned. Pre-fix [keyed] re-appended EVERY child on any update
   (N moves to shuffle one row); now only displaced nodes move. *)
let keyed_move_count initial next =
  let model = signal initial in
  let render () = h "ul" [] (each (get model) (fun i -> h ~key:(string_of_int i) "li" [] [ text (string_of_int i) ])) in
  let root = Fake.create_element "" in
  let _ = D.mount_root root render in
  Fake.reset_moves ();
  set model next;                         (* native: synchronous reconcile *)
  let order = texts_ (List.hd root.Fake.kids) in
  (!Fake.moves, order)

(* rotate one element to the front of 3: only that element moves (the other two are the LIS). *)
let%test "keyed reorder [1;2;3]->[3;1;2] performs exactly 1 move" =
  let (moves, order) = keyed_move_count [ 1; 2; 3 ] [ 3; 1; 2 ] in
  moves = 1 && order = "3,1,2"

(* move one element out of a run of 5: displacement is 1, not 5. *)
let%test "keyed reorder [1;2;3;4;5]->[1;2;5;3;4] performs exactly 1 move" =
  let (moves, order) = keyed_move_count [ 1; 2; 3; 4; 5 ] [ 1; 2; 5; 3; 4 ] in
  moves = 1 && order = "1,2,5,3,4"

(* re-rendering the SAME order must move nothing (no append-storm on a no-op update). *)
let%test "keyed same order performs 0 moves" =
  let (moves, order) = keyed_move_count [ 1; 2; 3; 4 ] [ 1; 2; 3; 4 ] in
  moves = 0 && order = "1,2,3,4"

(* a full reversal of 4 has an LIS of length 1, so the minimal move count is n-1 = 3 — and the
   result is still correct. (This is the worst case; it must not exceed n-1.) *)
let%test "keyed reversal [1;2;3;4]->[4;3;2;1] performs n-1 moves, correctly" =
  let (moves, order) = keyed_move_count [ 1; 2; 3; 4 ] [ 4; 3; 2; 1 ] in
  moves = 3 && order = "4,3,2,1"

(* a swap of the two ends keeps the middle in place: [1;2;3;4;5]->[5;2;3;4;1]. The LIS is the
   middle run 2,3,4, so only the two ends move (2 moves), not 5. *)
let%test "keyed end-swap moves only the two ends" =
  let (moves, order) = keyed_move_count [ 1; 2; 3; 4; 5 ] [ 5; 2; 3; 4; 1 ] in
  moves = 2 && order = "5,2,3,4,1"

(* a FRESH node inserted in the middle is placed correctly (insert_before with a ref node), and
   the surrounding kept nodes don't move — the original code only ever appended, so mid-insert is
   the path most prone to mis-positioning. *)
let%test "keyed mid-insert positions the new node without moving the kept ones" =
  let (moves, order) = keyed_move_count [ 1; 2; 3 ] [ 1; 9; 2; 3 ] in
  moves = 0 && order = "1,9,2,3"

(* combined: prepend a new node AND rotate — [1;2;3]->[3;0;1;2]: 0 is fresh, 3 moves to front,
   1 and 2 stay (the LIS). Order correct, only the rotated node counts as a move. *)
let%test "keyed insert + reorder together" =
  let (moves, order) = keyed_move_count [ 1; 2; 3 ] [ 3; 0; 1; 2 ] in
  moves = 1 && order = "3,0,1,2"

let%test_unit "text patched in place" =
  let t_ = signal "a" in
  let render2 () = h "p" [ attr "data-x" (get t_) ] [ text (get t_) ] in
  let r2 = Fake.create_element "" in
  let _ = D.mount_root r2 render2 in
  set t_ "b";
  let ptext () = match (List.hd r2.Fake.kids).Fake.kids with x :: _ -> x.Fake.text | [] -> "" in
  Hunt_unit.check_eq "text patched in place" ~expected:"b" ~got:(ptext ())

let%test_unit "attr patched in place" =
  let t_ = signal "a" in
  let render2 () = h "p" [ attr "data-x" (get t_) ] [ text (get t_) ] in
  let r2 = Fake.create_element "" in
  let _ = D.mount_root r2 render2 in
  set t_ "b";
  Hunt_unit.check_eq "attr patched in place"
    ~expected:"b" ~got:(Option.value ~default:"" (List.assoc_opt "data-x" (List.hd r2.Fake.kids).Fake.attrs))

(* on_mount OWNER SCOPE (the leak regression): a [watch] started inside on_mount — the documented
   place to subscribe — must register its disposer on the OWNING component, so it is torn down on
   that component's unmount, not leaked for the page's life. We mount a comp whose on_mount watches
   a shared signal, flush mounts, then unmount the root: the signal's subscriber count must return to
   baseline. Pre-fix, flush_mounts ran the callback under the root cleanups, so the watch's disposer
   landed on the root and the subscription survived the comp's unmount. *)
let%test "on_mount watch is scoped to its component and disposes on unmount" =
  let saved_browser = !is_browser in
  is_browser := true;
  let s = signal 0 in
  let base = List.length (Atomic.get s.subs) in
  let comp_v = comp ~cid:"mounter" (fun () ->
      on_mount (fun () -> ignore (watch (fun () -> ignore (get s)) : unit -> unit));
      fun () -> text "x") in
  let root = Fake.create_element "" in
  let dispose_root = D.mount_root_disposable root (fun () -> comp_v) in
  flush_mounts ();
  let after_mount = List.length (Atomic.get s.subs) in
  dispose_root ();
  let after_unmount = List.length (Atomic.get s.subs) in
  is_browser := saved_browser;
  after_mount = base + 1 && after_unmount = base

(* …and no accumulation across many mount/unmount cycles (the unbounded-over-row-churn shape): each
   cycle's watch must come and go, so the subscriber count is flat, not climbing by one per cycle. *)
let%test "on_mount watch does not accumulate across N mount/unmount cycles" =
  let saved_browser = !is_browser in
  is_browser := true;
  let s = signal 0 in
  let base = List.length (Atomic.get s.subs) in
  let cycle () =
    let comp_v = comp ~cid:"mounter" (fun () ->
        on_mount (fun () -> ignore (watch (fun () -> ignore (get s)) : unit -> unit));
        fun () -> text "x") in
    let root = Fake.create_element "" in
    let dispose_root = D.mount_root_disposable root (fun () -> comp_v) in
    flush_mounts ();
    dispose_root ()
  in
  for _ = 1 to 50 do cycle () done;
  is_browser := saved_browser;
  List.length (Atomic.get s.subs) = base

(* a component that mounts through a RE-RENDER after boot (signed in → the room view replaces the join
   form) gets its on_mount in that same flush — pre-fix it sat in the queue until the next navigation,
   so a mount-time heartbeat/subscription/focus silently never happened. *)
let%test "after boot, a component mounted by a re-render runs its on_mount in that flush" =
  let saved_browser = !is_browser in
  is_browser := true;
  let shown = signal false and ran = ref 0 in
  let child = comp ~cid:"late" (fun () -> on_mount (fun () -> incr ran); fun () -> text "in") in
  let root = Fake.create_element "" in
  let dispose_root = D.mount_root_disposable root (fun () -> if get shown then child else text "out") in
  flush_mounts ();                                (* the boot *)
  let before = !ran in
  flush_sync (fun () -> set shown true);          (* a later re-render mounts the child *)
  let after = !ran in
  dispose_root ();
  is_browser := saved_browser;
  before = 0 && after = 1

(* the scroll primitives are browser-only: on the server they are inert, so a component that reads the
   scroll position in a handler or jumps a feed still renders (SSR never dispatches events) *)
let%test "target_number / Browser.scroll_to are inert on the server" =
  Browser.scroll_to ".feed" 0.;
  target_number "scrollTop" = 0.

let%test "numbers render as markup writes them: in text and in an SVG attribute" =
  let t = function Text s -> s | _ -> "?" in
  t (node 3.) = "3" && t (node 2.5) = "2.5" && t (node 7) = "7" && t (node (-0.125)) = "-0.125"
  && num 12 = "12" && num 0.5 = "0.5" && num 40. = "40" && num "50%" = "50%" && num (1. /. 3.) = "0.333333333333"

let%test "flash: the server takes it once per render (seeding it), and a render without one shows none" =
  Data.clear_seed ();
  let pending = ref [ ("flash", "Saved"); ("alert", "Not possible") ] in
  Flash.set_provider (fun k -> let m = List.assoc_opt k !pending in pending := List.remove_assoc k !pending; m);
  let first = flash () and again = flash () and wrong = alert () in
  let seeded = Hashtbl.find_opt (Data.seed_table ()) Flash.seed_key = Some "Saved" in
  Data.clear_seed ();
  let next_page = flash () and no_alert = alert () in
  Flash.set_provider (fun _ -> None);
  first = Some "Saved" && again = Some "Saved" && wrong = Some "Not possible" && seeded && next_page = None
  && no_alert = None

let%test "pathname: the current path, absolute, without its query" =
  let r = Router.make ~base:"/p" () in
  Router.activate r;
  Router.set_path r "/p/den/7?tab=notes";
  let a = pathname () in
  Router.set_path r "/p";
  a = "/p/den/7" && (pathname () = "/p" || pathname () = "/p/")

let%test "Per_render: each render has its own value — one request never sees another's" =
  let k : int ref Per_render.key = Per_render.key () in
  let a = Data.with_context (fun () -> let r = Per_render.get_or k (fun () -> ref 0) in incr r; incr r; !(Per_render.get_or k (fun () -> ref 100))) in
  let b = Data.with_context (fun () -> Per_render.get k) in
  a = 2 && b = None

let%test "a render's context is its own: nothing it seeds or sets outlives it, and a nested one restores the outer" =
  let k : string Per_render.key = Per_render.key () in
  Data.with_context (fun () ->
      Per_render.set k "outer";
      Data.put_seed "page" "1";
      let inner = Data.with_context (fun () -> Per_render.set k "inner"; Data.put_seed "page" "2"; Per_render.get k) in
      inner = Some "inner" && Per_render.get k = Some "outer" && Hashtbl.find_opt (Data.seed_table ()) "page" = Some "1")
  && Data.with_context (fun () -> Per_render.get k = None)

(* the per-request leak: a server render's [watch]/[memo] used to file its disposer in the process-wide
   root scope, where nothing ever ran it — so a long-lived signal it read kept one more subscriber, and
   the process one more closure, per request, forever *)
let%test "a server render's cleanups run when its context ends: a long-lived signal keeps no subscriber from it" =
  let global = signal 1 in
  let cleaned = ref 0 in
  let render () =
    Data.with_context (fun () ->
        let doubled = memo (fun () -> get global * 2) in
        let (_stop : unit -> unit) = watch (fun () -> ignore (get doubled)) in
        on_cleanup (fun () -> incr cleaned);
        to_html (h "b" [] [ Text (string_of_int (peek doubled)) ]))
  in
  let pages = List.init 50 (fun _ -> render ()) in
  List.for_all (( = ) "<b>2</b>") pages && !cleaned = 50 && Atomic.get global.subs = []

let%test "a render's cleanups run even when it raises, and one failing cleanup never skips the rest" =
  let ran = ref [] in
  (try
     Data.with_context (fun () ->
         on_cleanup (fun () -> ran := "first" :: !ran);
         on_cleanup (fun () -> failwith "boom");
         on_cleanup (fun () -> ran := "last" :: !ran);
         failwith "render failed")
   with Failure _ -> ());
  List.rev !ran = [ "last"; "first" ]

let%test "on_key / Browser.focus are inert on the server: no shortcut ever fires during SSR" =
  let fired = ref false in
  Browser.focus "[data-search]";
  on_key (fun _ -> fired := true);
  not !fired

(* search params: decoded like a form (%XX, '+'), a bare key is "", a malformed escape stays literal *)
let%test "Router.parse_query decodes like a form" =
  Router.parse_query "slow=1&q=two+words&x=a%20b%2Fc&flag&bad=%zz&tail=%4" =
    [ ("slow", "1"); ("q", "two words"); ("x", "a b/c"); ("flag", ""); ("bad", "%zz"); ("tail", "%4") ]
  && Router.parse_query "" = []

(* a target's query never reaches route matching; it feeds query/query_params, reactively *)
let%test "set_path splits the target: routes see the path, query sees the search" =
  let r = Router.make ~base:"/app" () in
  Router.activate r;
  Router.set_path r "/app/den/oasis?slow=1&who=fen#bottom";
  let path1 = Router.current_path r and slow1 = query "slow" and who1 = query "who" in
  let seen = ref [] in
  let stop = watch (fun () -> seen := query "slow" :: !seen) in
  Router.set_path r "/app/den/oasis";
  stop ();
  path1 = "/den/oasis" && slow1 = Some "1" && who1 = Some "fen"
  && Router.current_path r = "/den/oasis" && query "slow" = None
  && List.hd !seen = None

(* ──── batching / re-entrancy / flush_sync ──── *)

(* the value write is synchronous even though the effect flush is batched: [get]/[peek] right
   after [set] must observe the new value (only the re-render is deferred). *)
let%test "get right after set sees the new value (write is synchronous)" =
  let s = signal 0 in
  set s 7;
  peek s = 7 && (let seen = ref (-1) in flush_sync (fun () -> set s 9; seen := peek s); !seen = 9)

(* K writes in ONE batch (= one handler turn) re-render a subscribing component exactly ONCE,
   not K times. We count renders via the reconcile render thunk over the Fake backend. *)
let%test "K writes in one batch render the subscriber once" =
  let n = signal 0 in
  let renders = ref 0 in
  let render () = incr renders; h "p" [] [ text (string_of_int (get n)) ] in
  let root = Fake.create_element "" in
  let _ = D.mount_root root render in
  let after_mount = !renders in
  flush_sync (fun () -> for i = 1 to 20 do set n i done);
  let one_batch = !renders - after_mount in
  one_batch = 1 && (match (List.hd root.Fake.kids).Fake.kids with t :: _ -> t.Fake.text = "20" | [] -> false)

(* diamond de-dup: two signals both feed one component; setting BOTH in a batch re-renders the
   component ONCE (the shared reaction is marked once, not once per path). *)
let%test "diamond: two signals into one component, both set in a batch, render once" =
  let a = signal 0 and b = signal 0 in
  let renders = ref 0 in
  let render () = incr renders; h "p" [] [ text (string_of_int (get a + get b)) ] in
  let root = Fake.create_element "" in
  let _ = D.mount_root root render in
  let after_mount = !renders in
  flush_sync (fun () -> set a 1; set b 1);
  !renders - after_mount = 1
  && (match (List.hd root.Fake.kids).Fake.kids with t :: _ -> t.Fake.text = "2" | [] -> false)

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

(* ──── memo ──── *)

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

(* ──── hydration tag-validation (SSR/CSR drift recovery) ──── *)

(* helper: a Fake DOM element with the given tag, parented under a fresh container, as if SSR
   emitted it — the adoptee hydrate will be handed *)
let drifted_container child = let c = Fake.create_element "root" in Fake.append c child; c

(* a <div> vnode hydrating against an SSR <span> must NOT adopt the span and then patch the wrong
   node — it creates the div fresh and swaps it in. Pre-fix, hydrate adopted childNodes[i] with no
   tag check, so the live node would be a <span> wearing div attributes. *)
let%test "hydrate recovers from element tag drift (div vnode vs span dom)" =
  let container = drifted_container (Fake.create_element "span") in
  let _ = D.mount_root container (fun () -> h "div" [ attr "id" "x" ] [ text "hi" ]) in
  (match container.Fake.kids with
   | [ only ] -> only.Fake.tag = Some "div" && List.assoc_opt "id" only.Fake.attrs = Some "x"
   | _ -> false)

(* a text vnode hydrating against an SSR element must recover to a real text node (not adopt the
   element and call set_text on it). *)
let%test "hydrate recovers from text-vs-element drift" =
  let container = drifted_container (Fake.create_element "p") in
  let _ = D.mount_root container (fun () -> text "plain") in
  (match container.Fake.kids with
   | [ only ] -> Fake.is_text only && only.Fake.text = "plain"
   | _ -> false)

(* an element vnode hydrating against an SSR text node likewise recovers to a real element. *)
let%test "hydrate recovers from element-vs-text drift" =
  let container = drifted_container (Fake.create_text "stray") in
  let _ = D.mount_root container (fun () -> h "section" [] [ text "ok" ]) in
  (match container.Fake.kids with
   | [ only ] -> only.Fake.tag = Some "section"
   | _ -> false)

(* a correct outer shell with a DRIFTED nested child: the parent is adopted in place, only the
   wrong child is recovered locally — drift recovery is surgical, not a whole-subtree teardown. *)
let%test "hydrate recovers a drifted nested child while keeping the matching parent" =
  let inner_wrong = Fake.create_element "b" in
  let outer = Fake.create_element "ul" in
  Fake.append outer inner_wrong;
  let container = drifted_container outer in
  let adopted_outer = List.hd container.Fake.kids in
  let _ = D.mount_root container (fun () -> h "ul" [] [ h "li" [] [ text "1" ] ]) in
  let outer' = List.hd container.Fake.kids in
  (* same parent node object adopted (identity preserved), but its child is now an <li>, not <b> *)
  outer' == adopted_outer && outer'.Fake.tag = Some "ul"
  && (match outer'.Fake.kids with [ li ] -> li.Fake.tag = Some "li" | _ -> false)

(* a MATCHING shell still adopts in place (no needless re-create): the same node object is reused,
   its text patched — the drift guard must not regress the happy path. *)
let%test "hydrate still adopts a matching node in place" =
  let p = Fake.create_element "p" in
  Fake.append p (Fake.create_text "old");
  let container = drifted_container p in
  let adopted = List.hd container.Fake.kids in
  let _ = D.mount_root container (fun () -> h "p" [] [ text "old" ]) in
  let p' = List.hd container.Fake.kids in
  p' == adopted && p'.Fake.tag = Some "p"

(* per-request Head isolation: each render context (a [Platform.with_data_context] binding — fiber-local
   on the concurrent server, the reset fallback outside Eio) gets its OWN Head registry, so one render's
   <title>/meta can never leak into the next. Unit-level proof of the server fix; the http suite proves
   it end-to-end (a no-title /hello after a titled /). *)
let%test "Head registry is per-context — tags do not leak across renders" =
  let sub h n =
    let nh = String.length h and nn = String.length n in
    let rec go i = i + nn <= nh && (String.sub h i nn = n || go (i + 1)) in
    nn = 0 || go 0
  in
  let h1 = Platform.with_data_context (fun () -> Head.title "Page A"; Head.to_ssr ()) in
  let h2 = Platform.with_data_context (fun () -> Head.title "Page B"; Head.to_ssr ()) in
  let h3 = Platform.with_data_context (fun () -> Head.to_ssr ()) in
  sub h1 "Page A"
  && (not (sub h1 "Page B"))
  && sub h2 "Page B"
  && (not (sub h2 "Page A"))  (* B's render must not see A's title *)
  && (not (sub h3 "Page A"))
  && (not (sub h3 "Page B"))  (* a no-title render is empty — the exact /hello leak, guarded *)

(* per-request Router isolation: the SSR driver activates a per-request CLONE of the app router (its own
   path signal), so two concurrent requests to one app never share the current path (a wrong-route
   hazard). A later render must start fresh, not inherit the prior render's path. *)
let%test "Router active app + path are per-context — a fresh render does not inherit the prior route" =
  let r = Router.make ~base:"" () in
  let _ =
    Platform.with_data_context (fun () ->
        Router.activate (Router.clone_for_render r);
        Router.set_path (Router.current ()) "/was-here")
  in
  let fresh =
    Platform.with_data_context (fun () ->
        Router.activate (Router.clone_for_render r);
        Router.current_path (Router.current ()))
  in
  fresh = "/"

(* the tail a catch-all page reads as [rest] is the SAME shape whether the page is a matched nested
   catch-all (/docs/* → "a/b") or the root not-found fallback: no leading slash, so a template's
   "/{rest}" renders "/a/b", never "//a/b" *)
let%test "Router: the not-found tail and a matched catch-all tail share one shape (no leading slash)" =
  let tail_at path =
    Platform.with_data_context (fun () ->
        let r =
          Router.make ~base:"" ~not_found:(fun () () -> text (Router.param_or "*" "?")) ()
          |> Router.page "/docs/*" (fun () () -> text (Router.param_or "*" "?"))
        in
        let r = Router.clone_for_render r in
        Router.activate r;
        Router.set_path r path;
        ignore (to_html (Router.outlet r));
        (Router.param_or "*" "?", Router.rendered_not_found r))
  in
  tail_at "/docs/a/b" = ("a/b", false) && tail_at "/nope/x" = ("nope/x", true)

(* islands: the server half — the marker, its props, the per-render flag, the document slot *)
let%test "Island.render: the SSR'd view inside a marker carrying the name + the props JSON" =
  let island_ = Island.v "web/components/greeter.mlx" Sift.string (fun who () () -> h "b" [] [ text ("hi " ^ who) ]) in
  let html = Platform.with_data_context (fun () -> to_html (Island.render island_ "ana")) in
  Hunt_unit.contains html {|<fennec-island data-island="greeter" data-props="&quot;ana&quot;"|}
  && Hunt_unit.contains html "<b>hi ana</b></fennec-island>"

let%test "Island: the props round-trip through the codec (what the browser decodes)" =
  let island_ = Island.v "web/components/greeter.mlx" Sift.string (fun _ () () -> text "") in
  Island.decode island_ (Sift.encode_json Sift.string "bo") = Ok "bo" && Island.name island_ = "greeter"

let%test "Island.used is per render: set by a render, fresh in the next context" =
  let island_ = Island.plain "x.mlx" (fun () () -> text "") in
  let used_after_render = Platform.with_data_context (fun () -> ignore (to_html (Island.render island_ ())); Island.used ()) in
  let fresh = Platform.with_data_context (fun () -> Island.used ()) in
  used_after_render && not fresh

let%test "Doc.scripts: a SPA boots its bundle; a static page ships nothing, or the islands bundle with an island" =
  let ctx ?(bundle = "") islands = { Doc.head = ""; lang = ""; data = "SEED"; body = ""; styles = ""; client_js = ""; bundle; islands } in
  to_html (Doc.scripts (ctx false)) = ""
  && to_html (Doc.scripts (ctx true)) = {|<script>SEED</script><script src="/_apps/fennec_islands/main.js" defer></script>|}
  && to_html (Doc.scripts (ctx ~bundle:"/_apps/den/main.js" true)) = {|<script>SEED</script><script src="/_apps/den/main.js" defer></script>|}

let%test "now is the wall clock (seconds since the epoch, sub-second)" =
  let t = now () in
  t > 1.7e9 && t < 4e9 && Float.rem t 1. <> 0. || now () <> t

let%test "Head.lang: the page's language reaches <html lang> (Doc.lang), last one wins, never a <head> tag" =
  let contains h n =
    let nh = String.length h and nn = String.length n in
    let rec go i = i + nn <= nh && (String.sub h i nn = n || go (i + 1)) in
    go 0
  in
  let declared, head, ctx_lang =
    Platform.with_data_context (fun () ->
        Head.lang "en";
        Head.title "Over ons";
        Head.lang "nl";
        let ctx = { Doc.head = Head.to_ssr (); lang = Option.value (Head.resolved_lang ()) ~default:""; data = ""; body = ""; styles = ""; client_js = ""; bundle = ""; islands = false } in
        (Head.resolved_lang (), Head.to_ssr (), Doc.lang ctx))
  in
  let undeclared = Platform.with_data_context (fun () -> Head.resolved_lang ()) in
  declared = Some "nl" && ctx_lang = "nl" && (not (contains head "lang")) && contains head "Over ons"
  && undeclared = None
  && Doc.lang ~default:"de" { Doc.head = ""; lang = ""; data = ""; body = ""; styles = ""; client_js = ""; bundle = ""; islands = false } = "de"
