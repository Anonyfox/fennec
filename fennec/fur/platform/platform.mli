(** Native-vs-browser surface, resolved at {b link time} via a dune virtual library — not via
    runtime hook refs. [Fur.native] provides inert SSR-safe stubs; [Fur.browser] provides the
    js_of_ocaml implementations. A client bundle cannot be linked without a real platform, and
    browser code cannot reach the SSR build.

    Most code reaches this surface indirectly (through {!Fur.Data} and DOM event helpers).
    The one direct use is per-request isolation in the SSR driver: wrap each render in
    {!with_data_context} so concurrent requests never share a seed table, then read the
    accumulated seed back via {!seed_table}:

    {[
      let html =
        with_data_context (fun () ->
          set_data_source fetch_resource;   (* key -> callback -> unit *)
          let body = render_app () in       (* resources fill the seed during render *)
          shell ~seed:(seed_table ()) body)
    ]} *)

(** {1 Ambient event (read inside DOM event handlers)} *)

(** The [event.target.value] of the currently dispatched event. Call inside a DOM event handler. *)
val event_value : unit -> string

(** The [event.target.checked] state. Call inside a checkbox event handler. *)
val event_checked : unit -> bool

(** The [event.key] string. Call inside a keyboard event handler. *)
val event_key : unit -> string

(** A numeric property of [event.target] ([scrollTop], [selectionStart], …); [0.] when absent. *)
val event_number : string -> float

(** Call [event.preventDefault()] on the currently dispatched event. *)
val event_prevent_default : unit -> unit

(** Put a string on the drag event's [dataTransfer] (as [text/plain], effect "move"). *)
val event_drag_set : string -> unit

(** The [text/plain] string on the drop event's [dataTransfer] ([""] when none). *)
val event_drag_get : unit -> string

(** A full page load of [url] ([window.location.assign]); no-op off the browser. *)
val location_assign : string -> unit

(** {1 localStorage} *)

(** Read a value from [localStorage]; [None] when absent or in SSR. *)
val local_get : string -> string option

(** Write a value to [localStorage]. No-op in SSR. *)
val local_set : string -> string -> unit

(** Remove a key from [localStorage]. No-op in SSR. *)
val local_remove : string -> unit

(** {1 Page-wide keys} *)

(** [on_keydown f] runs [f] for every [keydown] on the document, the event current while it runs (so
    {!event_key} / {!event_prevent_default} read it), and returns its removal. No-op off the browser. *)
val on_keydown : (unit -> unit) -> unit -> unit

(** The current event's target is somewhere text is typed: an input, a textarea, a select, or
    contenteditable content. [false] off the browser. *)
val event_in_field : unit -> bool

(** The current keyboard event is a chord with Ctrl, Cmd (meta) or Alt. [false] off the browser. *)
val event_chord : unit -> bool

(** Focus the first element matching the CSS selector (and select an input's text). No-op off the
    browser or when nothing matches. *)
val focus : string -> unit

(** {1 Scrolling} *)

(** Set the [scrollTop] of the first element matching the CSS selector. No-op in SSR or when nothing
    matches. *)
val scroll_to : string -> float -> unit

(** {1 History API} *)

(** Push a new URL onto the browser's history stack ([window.history.pushState]).
    No-op in SSR (path changes are handled by the router's signal directly). *)
val push_state : string -> unit

(** {1 Time} *)

(** Wall-clock seconds since the Unix epoch — [Unix.gettimeofday] natively, [Date.now () /. 1000.] in
    the browser. *)
val now : unit -> float

(** {1 Scheduling} *)

(** [set_interval secs f] runs [f] every [secs] seconds ([setInterval]) and returns its cancel. On
    native it never runs and the cancel is a no-op: SSR renders once and never ticks. *)
val set_interval : float -> (unit -> unit) -> unit -> unit

(** [schedule f] runs [f] on the next microtask in the browser ([queueMicrotask]), so a whole
    event handler's signal writes coalesce into one effect flush. On native it runs [f]
    immediately (synchronous), so SSR and the unit tests keep their deterministic, synchronous
    after-[set] behavior. The Fur scheduler calls this only in browser contexts; the native
    implementation exists for symmetry. *)
val schedule : (unit -> unit) -> unit

(** {1 Per-request SSR data context} *)

(** [with_data_context f] runs [f] with a fresh, isolated per-request data context (the seed table +
    the fetch source). On the concurrent native server it is {b fiber-local}, so simultaneous SSR
    requests never share a seed table; on the browser (one document) it is the single global context.
    Outside an Eio run the accessors below degrade to a process-global context (single-threaded, safe). *)
val with_data_context : (unit -> 'a) -> 'a

(** The current request's seed table ([key → JSON-string payload]). *)
val seed_table : unit -> (string, string) Hashtbl.t

(** The current request's fetch source (resolves a resource key to a JSON payload via a callback). *)
val data_source : unit -> string -> (string -> unit) -> unit

(** Replace the current request's fetch source. *)
val set_data_source : (string -> (string -> unit) -> unit) -> unit

(** The current request's [locals] map — a generic, type-erased ([Obj.t]) store for the Fur.core
    per-request singletons (the {!Fur.Head} tag registry under ["head"], the active {!Fur.Router} under
    ["router"]) whose types live above this layer. Fiber-local on the native server (so concurrent
    renders never share them); a single global on the browser (one document). Each owner lazily fills
    its key and casts back. *)
val slot_get : string -> Obj.t option

val slot_set : string -> Obj.t -> unit
