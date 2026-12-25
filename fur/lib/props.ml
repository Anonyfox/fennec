open Reactive
open Markup

(* Setup runs once, and the props stay current.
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
