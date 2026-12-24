(** The frozen public contract of the Fur runtime core.

    Abstract types make invalid states unrepresentable; this [.mli] is also a recompile
    firewall — editing the [.ml] body never recompiles dependents. Internals (reaction,
    run_effect, the effect tracker, flatten/escape, take_seed, Head counter, etc.) are hidden.

    {2 The component shape — ONE function returning JSX}

    A component is, at runtime, a SETUP thunk returning a RENDER thunk ({!comp} takes
    [unit -> (unit -> vnode)]). The boundary is the same as Solid/Svelte's "component body runs
    once, reactivity lives in the markup":
    - {b SETUP runs ONCE} per mounted instance — every [let … in] (and [let open … in], a
      [let () = …] side effect) in the body: create {!signal}s, {!Pulse.subscribe}, {!on_mount},
      derive-once values.
    - {b RENDER re-runs} whenever a signal it {!get}s changes — and the render is the {b trailing
      expression of the body}. The same code drives SSR and post-hydration interactivity.
    - {b PROPS stay live} (React/Vue-identical): when a parent re-renders [<Lane cards=(…)/>], the
      kept [Lane] instance gets the new [cards] — its render re-runs with them and every function
      its setup defined sees them — while its setup (state, subscriptions, timers) does NOT re-run.
      A plain value the setup derives from a prop ([let n = List.length cards in]) is the mount-time
      snapshot, exactly like Vue's destructured props: derive it in the markup or a {!memo}. To
      start a child over (fresh setup) when something changes, give it a [key] that changes.

    In a [.mlx] file the author writes the render as that trailing expression and the fur ppx
    emits the [fun () ->] wrapper — there is NO manual render-thunk split:

    {[
      (* the .mlx source — what userland writes: setup above, render JSX trailing. The markup is
         JSX-identical: bare text is text, {expr} interpolates a value, <Component/> nests. *)
      let make ?(label = "count") () =
        let count = signal 0 in              (* SETUP — runs once per <Counter/> *)
        <span className="counter">           (* RENDER — re-runs on `count` change *)
          {label ^ ": "}
          <button onClick=(count -= 1)>−</button>
          <span className="count">{!count}</span>
          <button onClick=(count += 1)>+</button>
        </span>
    ]}

    Resolution rules:
    - {b [let make … () = <trailing render>]} — a component whose param list ends in [()] (the
      instance contract; the JSX desugar always calls [make ~props ()]). The ppx wraps the
      trailing expression as the render thunk. The explicit [let make … () = … fun () -> <jsx>]
      shape still compiles unchanged (it is detected as already-thunked) — migration is opt-in.
    - {b [let view = <jsx>]} — a component with NO local state: module-level [view] (+ any
      module-level setup bindings) is folded into the same [make] for you.
    - {b [let make ctx = <html>…]} — a non-unit final parameter is a server-only document shell
      (a plain [ctx -> vnode]), NEVER wrapped: the full-power escape hatch.

    {b The one footgun} (the same one Solid has): a setup [let x = get s in …] computes [x] ONCE
    at mount, so it is NOT reactive. Read the signal IN the markup ([(get s)] / [(!s)]) or use a
    {!memo}. The ppx emits a non-fatal warning on exactly that pattern (a setup binding whose RHS
    is a bare tracking read [get s] / [!s]); {!peek} (a deliberate snapshot) never warns.

    {2 JSX surface in a [.mlx] component file}  (JSX-identical; pure ppx + pre-pass, no type-safety loss)

    The markup is the React/Svelte surface a frontend developer already knows — bare text, [{expr}]
    interpolation, [<Component/>], scoped [[%%style]] — with full OCaml type safety underneath. The
    child-text surface is {b exactly HTML/JSX, with no fennec-specific surprise}: whitespace collapses
    (HTML rule), [{expr}] is the one value escape (JSX rule), a literal [{] or [<letter] must be escaped
    or quoted (JSX rule), and a literal [(] is just text. The one-line table:
    {v
      whitespace collapses / trims  → HTML-standard
      {expr} is the value escape     → JSX-standard ({} is the ONLY escape)
      { and <letter need escaping    → JSX-standard
      ( ) and prose punctuation      → plain text (no escape — JSX adds none either)
    v}
    - {b bare text is text}: [<h1>Welcome to Fennec 🦊</h1>], [<a>Sign in</a>] ([in] is an OCaml
      keyword, yet it reads fine — a fennec-owned [.mlx] pre-pass quotes child text BEFORE the parser,
      run in-process by [fennec mlx-pp] over a vendored mlx parser, see [fennec/fur/prepass/]). A
      literal [(] is text like any other character:
      [<p>Call us (now) — it's free!</p>] needs no quoting. Whitespace collapses/trims like JSX (source
      indentation between elements is dropped; inline runs collapse to one space).
    - {b [{expr}] interpolates a VALUE} (JSX-identical) — auto-wrapped in {!node}, so an
      [int]/[float]/[string]/[vnode] all render and userland never writes [node]:
      [<span>{!count}</span>], [<span>{label ^ ":"}</span>], [<h3>{(Data.value info).name}</h3>].
    - {b [{expr}] is ALSO how you nest a list/conditional/match whose body is itself JSX} (JSX-identical:
      [{}] is the single escape for values AND control flow) — a child that evaluates to a [vnode list]
      (an [each] / [List.map]) auto-wraps in {!frag}, so the idiom is [{each xs (fun x -> …)}] — no
      [frag], no [Array.to_list] for a list — and a conditional is [{if !ready then <ul>…</ul> else
      <p>…</p>}], a match [{match x with … -> <span>…</span>}]. Nested JSX inside the [{…}] gets the same
      bare-text treatment, to any depth.
    - {b [ "string" ] quoted text is the escape hatch} for text that must contain a literal [{] or
      [<letter] (JSX-standard), or significant edge/double whitespace (HTML collapses it, so quoting is
      the HTML-standard way to force it — e.g. ["✉  Dev mailbox"] keeps the double space). A literal
      [(] does NOT need it.
    - [!s] reads a signal and [s := v] writes it — the [.mlx] sugar for [(get s)] and [set s v], so a
      signal reads/writes with OCaml's native [!]/[:=] (a real ref uses [.contents] / [.contents <- v]);
    - [attrs=(expr)] on a plain element SPREADS an [attr list] into the element's attributes (React's
      [{...spread}]) — e.g. [<input attrs=(Form.input_attrs Fields.email) name="email" />] drops the
      codec-driven HTML5 constraints ([required]/[maxlength]/[type=email]) straight onto the input.
      Repeatable; the spread merges after the element's own labeled attrs. (On a {!comp} it stays a
      normal [attrs] prop.) Attribute values accept [{expr}] too: [<input value={draft} />].
    - {b Attribute NAMES are their literal HTML spelling} — [href], [name], [value], [rel], [id], and
      even the ones whose HTML name is an OCaml keyword: [class], [for], [type], [method], [open], [as], …
      all work. The fennec [.mlx] PRE-PASS ([fennec/fur/prepass/]) rewrites ANY keyword attribute name to
      the [fennec.fur.html] arg the ppx expects, BEFORE the vendored parser (which would lex it as a
      keyword) sees it — recording the edit so error columns stay exact:
      {v
        class → className   for → htmlFor   (every other keyword) → trailing _   (type_, open_, as_, …)
      v}
      So you write HTML: [<input type="email">], [<label for="email">], [<details open=true>],
      [<link rel="preload" as="script">]. A keyword the element doesn't type ([<div in="x">] → [in_]) is a
      clear "no ?in_ argument on <div>" — your cue to use [attrs=[Fur.attr "in" "x"]] (also how any
      hyphenated name like [hx-post] is written). Events are camelCase ([onClick]); [data_x]/[aria_x] lower
      to [data-x]/[aria-x]. A component's (uppercase-tag) props are NOT aliased — they are your OCaml labels.
    - {b Comments} are ordinary OCaml [(* … *)] and work anywhere in the markup — between children,
      between elements, inside a [{…}]. There is no separate JSX comment syntax.

    The component above desugars to the runtime API below ([h]/{!node}/{!comp}/{!get}) — the ppx
    emits the [fun () ->] render thunk that wraps the trailing JSX:

    {[
      let make ?(label = "count") () =
        let count = signal 0 in
        fun () ->
          h "span" [ class_ "counter" ]
            [ text (label ^ ": ");
              h "button" [ on "click" (fun () -> count -= 1) ] [ text "−" ];
              h "span" [ class_ "count" ] [ node (get count) ];
              h "button" [ on "click" (fun () -> count += 1) ] [ text "+" ] ]
    ]} *)

(** {1 Reactivity} *)

(** A reactive value of type ['a]. Reading it inside a {!watch} or {!comp} body automatically
    tracks it as a dependency; writing it re-runs every dependent effect synchronously.

    This is the primitive for local client-side UI state: counters with +/- buttons, toggles,
    input text, selected tabs, optimistic form state, and other values owned by one component or
    page. It is not a server subscription; for cross-client/server live data use Pulse live data
    and read the returned signal in Fur. *)
type 'a signal

(** [signal ?eq init] — create a local reactive signal with initial value [init]: a component's local
    state (a counter, a boolean toggle, a form field), re-rendering what reads it when it changes. An SSR page
    renders its initial value; it is live in the browser after hydration. [eq] is the
    equality predicate used to suppress spurious re-runs (default: structural [=], falling back to
    physical equality for a value [=] can't compare — one holding a closure — so it never raises). A typical
    interactive widget creates [let count = signal 0], renders [get count] (or [!count] in [.mlx]), and
    updates it from click handlers with {!set} (or [count := v] in [.mlx]), {!update}, [+=], or [-=]. *)
val signal : ?eq:('a -> 'a -> bool) -> 'a -> 'a signal

(** Read the current signal value WITHOUT registering it as a dependency. Use inside effects
    that need the current value but must not re-run when it changes. *)
val peek : 'a signal -> 'a

(** Read the signal value, registering it as a dependency of the enclosing reactive context
    ({!watch} or {!comp}). In a [.mlx] file the fur ppx accepts [!s] as the sugar for [get s] and
    [s := v] for [set s v] (in a JSX value child [(!count)], an attribute [value=(!draft)], an
    [onClick={s := v}], or an ordinary expression) — so a signal reads and writes with OCaml's native
    [!]/[:=]. Signals are not OCaml refs: a real ref in a [.mlx] is read with [r.contents] and written
    with [r.contents <- v] — the [!]/[:=] pair belongs to signals. *)
val get : 'a signal -> 'a

(** Set the signal to a new value; notifies dependents synchronously. Use from browser event
    handlers for local UI interactions such as button clicks. In a [.mlx] file [s := v] is the sugar. *)
val set : 'a signal -> 'a -> unit

(** [update s f] — set [s] to [f (peek s)]: a read-modify-write that does not track [s].
    This is the usual form for counters and other incremental local state. *)
val update : 'a signal -> ('a -> 'a) -> unit

(** [watch f] runs [f] immediately, tracking every {!get} inside it, then re-runs
    automatically whenever any tracked signal changes. Returns a stop function: call it to
    detach the effect permanently. *)
val watch : (unit -> unit) -> (unit -> unit)

(** [flush_sync f] runs [f] with signal writes batched, then SYNCHRONOUSLY flushes every pending
    re-render before returning (React [flushSync]-style). Inside [f] each {!set} only marks its
    dependents dirty and defers; when [f] returns, all dependent effects have re-run and the DOM
    reflects the final state. Use it when code must observe the post-write DOM in the same tick
    (otherwise the browser flush is a microtask). Nestable: only the outermost call flushes.

    Writes that re-render the same component collapse to a single pass — so [flush_sync] is also
    the explicit way to batch N writes (e.g. resetting several fields) into one render. *)
val flush_sync : (unit -> unit) -> unit

(** [batch f] groups the signal writes in [f] so dependents re-render once, like {!flush_sync}
    but read as "batch these writes" rather than "force a synchronous flush". Identical behavior;
    nestable. *)
val batch : (unit -> unit) -> unit

(** [memo ?eq f] is a derived, cached signal: [f] is a pure computation over other signals, and
    {!get} on the result returns its last value, recomputing lazily on first read after any
    dependency changed. Reading the memo many times between changes recomputes [f] at most once,
    and with batching it recomputes once per flush — so it is glitch-free and cheaper than a bare
    [get] that re-derives every read. [eq] (default structural, physical for a value holding a
    closure) suppresses downstream re-runs when the recomputed value is unchanged. *)
val memo : ?eq:('a -> 'a -> bool) -> (unit -> 'a) -> 'a signal

(** [s += n] — increment an int signal by [n]. Sugar for [update s (( + ) n)]. *)
val ( += ) : int signal -> int -> unit

(** [s -= n] — decrement an int signal by [n]. *)
val ( -= ) : int signal -> int -> unit

(** {1 Lifecycle} *)

(** [true] when running in the browser (js_of_ocaml context); [false] in native/SSR.
    Set by the runtime on hydration start; mutable so tests can override. *)
val is_browser : bool ref

(** [on_mount f] schedules [f] to run once immediately after the enclosing component's DOM
    is first inserted (browser-only; no-op in SSR). Use for subscriptions, focus, and
    one-time setup that requires a live DOM. *)
val on_mount : (unit -> unit) -> unit

(** [on_cleanup f] registers [f] to run when the enclosing component unmounts — the
    structural teardown for subscriptions registered via {!on_mount} or {!watch}. *)
val on_cleanup : (unit -> unit) -> unit

(** [every secs f] — run code periodically on the client: [f] every [secs] seconds for as long as the
    enclosing component is mounted (Meteor's [Meteor.setInterval], torn down on unmount). Call it in a
    component's setup. Browser-only: SSR never ticks. A heartbeat, a clock, a poll of something that can't push. *)
val every : float -> (unit -> unit) -> unit

(** [after secs f] — run [f] once, [secs] seconds from now (Meteor's [Meteor.setTimeout]). Fire and
    forget, in setup or an event handler: a "Copied!" that fades is
    [after 1.5 (fun () -> copied := false)]; one firing after its component unmounted just writes a
    signal nobody reads. Never fires on the server. *)
val after : float -> (unit -> unit) -> unit

(** [on_scroll f] — run [f] whenever the window scrolls or resizes, at most once per animation frame,
    and once on the first frame — for as long as the enclosing component is mounted. Call it in setup;
    read the geometry with {!Browser.rect} / {!Browser.viewport}: a reading-progress bar is
    [on_scroll (fun () -> Option.iter (fun r -> progress := …r.top…) (Browser.rect "#essay"))].
    Browser-only. *)
val on_scroll : (unit -> unit) -> unit

(** [on_key f] — page-wide keyboard shortcuts: [f key] for each key pressed anywhere on the page for as
    long as the enclosing component is mounted ([key] spelled as {!key} spells it: ["/"], ["j"],
    ["Escape"], ["ArrowDown"]). Call it in a component's setup. A key typed into a field (an input, a
    textarea, a select, contenteditable) is text, not a shortcut, and a chord with Ctrl, Cmd or Alt
    belongs to the browser — neither reaches [f]. Escape always does, so a field can be left by
    keyboard. Inside [f], {!prevent_default} keeps the browser's own action from happening too (["/"]
    opening Firefox's quick find). Browser-only: SSR registers nothing.

    {@ocaml skip[
      let () = on_key (function
        | "/" -> prevent_default (); Browser.focus "[data-search]"
        | "j" -> cursor += 1
        | "k" -> cursor -= 1
        | _ -> ())
    ]} *)
val on_key : (string -> unit) -> unit

(** Flush all pending {!on_mount} callbacks — called by the reconciler after a batch of DOM
    mutations, before returning control to the app. Not for userland code. *)
val flush_mounts : unit -> unit

(** {1 Ambient event (read inside DOM event handlers)} *)

(** The current input value ([event.target.value]) — valid only inside a DOM event handler. *)
val target_value : unit -> string

(** The current checkbox state ([event.target.checked]) — valid only inside a DOM event handler. *)
val target_checked : unit -> bool

(** The key string ([event.key]) — valid only inside a keyboard event handler. *)
val key : unit -> string

(** Ctrl + Enter (or Cmd + Enter) submits a textarea: [chord ()] — was Ctrl, Cmd (Meta) or Alt held
    during the current event? [onKeyDown=(if key () = "Enter" && chord () then send ())]. React's
    [e.ctrlKey || e.metaKey || e.altKey]. Valid inside an event handler; [false] on the server. *)
val chord : unit -> bool

(** Call [event.preventDefault()] on the current event — suppress the browser's default action. *)
val prevent_default : unit -> unit

(** Drag and drop: in an [onDragStart] handler, put what is being dragged on the drag — an id, say
    ([set_drag_data card.id]); the element needs [draggable=true]. A drop target's [onDragOver] calls
    {!prevent_default} to accept the drop, and its [onDrop] reads the id back with {!drag_data}. (Firefox
    starts no drag without data, so always set it.) *)
val set_drag_data : string -> unit

(** The dragged data inside an [onDrop] handler — what [onDragStart]'s {!set_drag_data} put there ([""]
    when the drop carries none, e.g. a file dragged in from outside). *)
val drag_data : unit -> string

(** A numeric property of the event's target — [target_number "scrollTop"] in an [onScroll] handler
    (React's [e.currentTarget.scrollTop]), ["selectionStart"] in an input's. [0.] when absent; valid
    only inside a DOM event handler. *)
val target_number : string -> float

(** Browser-only side effects, like storing data in the browser ([localStorage]: {!Browser.local_get} /
    [local_set] / [local_remove]). SSR stubs are no-ops or return safe defaults. *)
module Browser : sig
  (** [focus selector] focuses the first element matching [selector] and selects an input's text — the
      ["/"] that jumps to search. No-op in SSR or when nothing matches. *)
  val focus : string -> unit

  (** Read a value from [localStorage]; [None] when absent or in SSR. *)
  val local_get : string -> string option

  (** Write a value to [localStorage]. No-op in SSR. *)
  val local_set : string -> string -> unit

  (** Remove a key from [localStorage]. No-op in SSR. *)
  val local_remove : string -> unit

  (** [scroll_to selector top] sets the [scrollTop] of the first element matching [selector] — jump a
      feed back to its newest entry, say. No-op in SSR or when nothing matches. *)
  val scroll_to : string -> float -> unit

  (** An element's box, viewport-relative ([getBoundingClientRect]): [top < 0] once it starts
      scrolling past the top edge. *)
  type rect = { left : float; top : float; width : float; height : float }

  (** [rect selector] — the box of the first element matching [selector]; [None] in SSR or when
      nothing matches. *)
  val rect : string -> rect option

  (** The window's inner [(width, height)]; [(0., 0.)] in SSR. *)
  val viewport : unit -> float * float

  (** [copy text k] — put [text] on the clipboard (with the [execCommand] fallback for browsers or
      contexts without the Clipboard API), then [k ok]: [copy quote (fun ok -> copied := ok)]. No-op
      in SSR. *)
  val copy : string -> (bool -> unit) -> unit

  (** [save_image selector filename] — download the first [<img>] matching [selector] as a PNG
      ([filename]), drawn through a canvas (same-origin or CORS-enabled images). No-op in SSR or
      before the image has loaded. *)
  val save_image : string -> string -> unit
end

(** {1 Virtual DOM} *)

(** An immutable virtual DOM node — element, text, fragment, or component output.
    Compared structurally by the reconciler to compute minimal DOM patches. *)
type vnode

(** An element attribute or event listener, constructed with {!attr}, {!class_}, or {!on}. *)
type attr

(** A text node. *)
val text : string -> vnode

(** A verbatim HTML fragment inserted as-is (for pre-rendered templates or dynamic markup).
    Skipped by the reconciler's structural diff. *)
val raw : string -> vnode

(** A fragment: multiple sibling nodes with no wrapper element. Three ways it appears in [.mlx], all
    lowering here: the explicit JSX form [<>…</>]; automatically around a child that evaluates to a
    [vnode list] (an {!each} / [List.map] or any [{expr}] returning a list — see {!node}), so userland
    writes [{each xs f}] never [frag (each xs f)]; and around a multi-root [let view = <a/> <b/>]. Use
    [<>…</>] for a helper that returns several siblings (e.g. a shared document [<head>]). *)
val frag : vnode list -> vnode

(** [h ?key tag attrs children] — an HTML element. [key] is the reconciler's stable identity
    hint for list items (prefer {!with_key} when constructing from a list). *)
val h : ?key:string -> string -> attr list -> vnode list -> vnode

(** [comp ~cid ?key f] — a component. [cid] is its stable string identity used by the
    reconciler to match across renders. [f ()] is called once; it returns the render thunk
    that re-runs on signal changes. *)
val comp : cid:string -> ?key:string -> (unit -> (unit -> vnode)) -> vnode

(** [props ~eq p k] — what the fur ppx makes a component [make] with props call first (userland
    never writes it): [p] (the props, a tuple) lives in a per-instance cell handed to [k], the
    component's setup. Setup still runs ONCE per mounted instance; when the parent re-renders and
    the reconciler KEEPS the instance, the new props land in the cell instead of a second setup — so
    the render, and every function the setup defines, see the props the parent passes NOW (the
    React/Vue expectation). A plain value the setup derives from a prop ([let n = List.length cards])
    is computed once, at mount — derive it in the markup or a {!memo} to follow the prop. [eq]
    decides "unchanged" (the ppx emits field-wise [==]), skipping a needless re-render. *)
val props : eq:('p -> 'p -> bool) -> 'p -> ('p signal -> unit -> vnode) -> unit -> vnode

(** [on event handler] — an event-listener attribute. [event] is the DOM event name
    (e.g. ["click"]); [handler] is called synchronously on each event. *)
val on : string -> (unit -> unit) -> attr

(** [attr name value] — an HTML attribute (e.g. [attr "href" "/about"]). *)
val attr : string -> string -> attr

(** [class_ name] — shorthand for [attr "class" name]. *)
val class_ : string -> attr

(** [node v] — coerce a heterogeneous child: pass an [int], [float], [string], or [vnode]
    as a child of {!h} without explicit conversion. In [.mlx] userland writes the value escape
    [{expr}]; the pre-pass lowers it to a paren value-child and the ppx inserts {!node} there, so
    userland never spells [node] (an unsupported child type is still a compile error). Idempotent:
    an explicit [{node x}] is not re-wrapped. *)
val node : 'a -> vnode

(** Draw SVG in a component — a chart, an icon, a diagram: write [<svg>], [<g>], [<rect>], [<path>],
    [<circle>], [<line>], [<text>] … in [.mlx] like any element ([stroke-width] or [strokeWidth] alike),
    created in the SVG namespace and server-rendered in the first frame:
    [<svg viewBox="0 0 100 20"><rect x=(i * 24) width=(w) height=(12) fill="currentColor" /></svg>].
    [num v] is what a geometry attribute's value becomes: an [int] ([12]), a [float] ([0.5]; [40.] is
    ["40"]) or a [string] (["50%"]) — so numbers need no [string_of_*]. Floats render as markup writes
    them in {!node} too: a child [{3.}] is ["3"], never OCaml's ["3."]. *)
val num : 'a -> string

(** [skey v] — coerce a stable key to a string ([int] or [string]). *)
val skey : 'a -> string

(** [each xs f] — render a list of items in a component: [List.map f xs] accepting a mixed-type list
    via coercion, the one idiom for rendering a dynamic list of children. In [.mlx] a child [{each xs f}] is auto-wrapped in
    {!frag} (so no [frag]); for an array, convert at the call site with [Array.to_list]
    ([{each (Array.to_list arr) f}]) — one [each] typed over both list and array is not
    expressible in OCaml without modular implicits. *)
val each : 'a list -> ('a -> 'b) -> 'b list

(** Attach a stable reconciler key to an existing vnode (use when [h ~key] is inconvenient,
    e.g. on a component returned by a helper function). *)
val with_key : string -> vnode -> vnode

(** Serialize a vnode tree to HTML markup (SSR). Does NOT prepend a doctype. *)
val to_html : vnode -> string

(** [to_html_of make] — SSR-render a COMPONENT to HTML: run its setup ([make ()]), then its render
    thunk ([… ()]) once, and serialize the result. This is the component-shape double-apply
    ([make () ()]) folded into one call, so an inline component test reads
    [str_contains (to_html_of make) "…"] instead of spelling the two units. Props come first:
    [to_html_of (make ~label:"Body")]. *)
val to_html_of : (unit -> unit -> vnode) -> string

(** Like {!to_html}, but for each element it merges the declarations returned by [style] into that
    element's inline [style] attribute (the stylesheet decls go first, so an explicit inline [style=]
    still wins). [style] sees the element's tag and its plain string attributes. This is the generic
    seam the email CSS inliner builds on — it has no email knowledge of its own. *)
val to_html_styled : style:(tag:string -> attrs:(string * string) list -> string option) -> vnode -> string

(** [document root] — serialize the full page: [<!doctype html>] followed by {!to_html root}. [size] is about how
    many bytes it will be, for whoever knows. *)
val document : ?size:int -> vnode -> string

(** Wall-clock seconds since the Unix epoch, on the server AND in the browser — for code that runs on
    both, like an optimistic method stub stamping the row it predicts (the server's stamp replaces it). *)
val now : unit -> float

(** Format a timestamp as a date or "3 days ago", and parse one, in UTC and the same on both sides: [Fur.Time.date],
    [clock], [short], [long], [iso], [rfc822], [ago ~now], [parse], [days n]. See {!Fur_time}. *)
module Time = Fur_time

(** Query strings, built and parsed the same on both sides: [Fur.Url.with_query "/search" [ ("q", q) ]],
    [Fur.Url.encode], [query], [parse]. See {!Fur_url}. *)
module Url = Fur_url

(** {1 Head} *)

(** Document [<head>] management: components set metadata (title, OG tags, links) at any
    nesting depth; child-wins ordering means a page component's title overrides a layout's.
    {!Head.to_ssr} collects the resolved set for the SSR shell. *)
module Head : sig
  (** A single [<head>] tag: title, meta, link, inline script, or JSON-LD. *)
  type tag =
    | Title of string
    | Meta of (string * string) list
    | Link of (string * string) list
    | Script of (string * string) list * string
    | Json_ld of string
    | Lang of string  (** the document's language — placed on [<html lang>] by {!Doc.lang}, not in [<head>] *)

  (** Tag constructors — convenience wrappers over the [tag] type. *)
  module Tag : sig
    val title : string -> tag

    (** A [<meta>] tag. Give exactly one of [~name] (a name-meta — [description], [robots], [viewport],
        [theme-color]) or [~property] (a property-meta — Open Graph's [og:title], [article:*], any RDFa
        vocabulary); the positional string is the [content]. This is the ONE meta builder — there is no
        [og]/[twitter]/… sugar, so no vocabulary is privileged and none is missing. E.g.
        [Tag.meta ~name:"robots" "noindex"] or [Tag.meta ~property:"og:title" "Sandpaw Coffee"]. *)
    val meta : ?name:string -> ?property:string -> string -> tag
    val link : rel:string -> ?attrs:(string * string) list -> string -> tag
    val script : ?attrs:(string * string) list -> ?body:string -> unit -> tag
    (** Schema.org structured data from a document value — [Bson.doc [ ("@type", Bson.str "Product"); … ]]
        — rendered as plain JSON, safe inside its [<script>] whatever the strings hold. *)
    val json_ld : Bson.t -> tag
    val lang : string -> tag
  end

  (** The reactive source registry for the CURRENT request (server) / document (browser) — [(priority,
      tags)] pairs, one per {!use} call. It is per-request (fiber-local) on the concurrent server and the
      single global on the browser, so concurrent SSR renders never share or leak head tags. *)
  val sources : unit -> (int * tag list) list signal

  (** [use f] registers a dynamic (reactive) tag list from [f ()]. Re-evaluated when any
      signal read inside [f] changes. *)
  val use : (unit -> tag list) -> unit

  val title : string -> unit
  val description : string -> unit

  (** Register a [<meta>] — [~name] xor [~property], content positional (see {!Tag.meta}). One builder
      for every meta: [Head.meta ~name:"robots" "noindex"], [Head.meta ~property:"og:title" "…"]. *)
  val meta : ?name:string -> ?property:string -> string -> unit
  val link : rel:string -> ?attrs:(string * string) list -> string -> unit
  (** [Head.json_ld (Bson.doc [ ("@context", Bson.str "https://schema.org"); ("@type", Bson.str "Product"); … ])]
      — structured data for search results (a [<script type="application/ld+json">]). The document is
      encoded by the framework: valid JSON, and a ["</script>"] inside a description can't break out. *)
  val json_ld : Bson.t -> unit

  (** The page's language — a BCP 47 code ([Head.lang "nl"]). The document puts it on [<html lang>]
      through {!Doc.lang}, and the browser keeps [<html lang>] in step on client navigation. Like
      [title], the last one declared wins, so a layout can set a default a page overrides. *)
  val lang : string -> unit

  (** The language this render declared with {!lang}, if any (the SSR drivers fill {!Doc.ctx} from it). *)
  val resolved_lang : unit -> string option

  val tag_key : tag -> string

  (** Merge all sources by priority (child-wins), deduplicating by {!tag_key}. Pure. *)
  val resolve : (int * tag list) list -> tag list

  (** Render the current resolved head as an HTML string for SSR injection. *)
  val to_ssr : unit -> string
end

(** {1 Data} *)

(** Async data resources with fast-render seeds.

    A resource is declared once (e.g. [let user = Data.string "user_id"]), loads on first
    render, seeds the hydrated client from the SSR pass (so the first client render is
    synchronous from the seed), and exposes {!Data.refetch} for mutations.

    Use {!Data} for request/SSR data that should be fetched and seeded. For UI-only values owned
    by a component, use {!signal}. For shared realtime collections, use Pulse. *)
(** One value per render, for libraries built on Fur — a connection's store, a signed-in user's
    client — anything that must never be shared between two people's pages. On the server each SSR render (one
    request) has its own value; in the browser there is one document, so one value for its life. A key
    is made once, at module level, with its type fixed:

    {@ocaml skip[
      let client_key : client Fur.Per_render.key = Fur.Per_render.key ()
      let client () = Fur.Per_render.get_or client_key make
    ]} *)
module Per_render : sig
  (** A slot holding one ['a] per render. *)
  type 'a key

  (** A fresh slot — make each once, at module level. *)
  val key : unit -> 'a key

  (** This render's value, if one was set. *)
  val get : 'a key -> 'a option

  (** Set this render's value. *)
  val set : 'a key -> 'a -> unit

  (** [get_or k make] — this render's value, made (once per render) by [make ()] when absent. *)
  val get_or : 'a key -> (unit -> 'a) -> 'a
end

(** What a page loads: the server writes it into the page, and the browser begins with that. *)
module Data : sig
  (** A loaded (or loading) resource of type ['a]. *)
  type 'a t

  (** The current request's seed table ([key → JSON-string], filled by the server, read by the client
      on hydration). It is {b fiber-local} on the concurrent server (see {!with_context}), so
      simultaneous SSR requests never share it. Mutate via {!put_seed} / {!clear_seed}. *)
  val seed_table : unit -> (string, string) Hashtbl.t

  (** [with_context f] runs [f] with a fresh, isolated per-request data context (the seed table + the
      fetch source). The SSR driver wraps each concurrent render in it; on the browser / outside an
      Eio run it is the single global context. *)
  val with_context : (unit -> 'a) -> 'a

  (** Write a key/value pair into the current request's seed (server-side). *)
  val put_seed : string -> string -> unit

  (** Clear all seed entries (e.g. between requests in a test). *)
  val clear_seed : unit -> unit

  (** [set_source f] installs the fetch strategy for the current request: [f key callback] resolves a
      resource key to a JSON string and calls [callback] with it. Set by the app's data layer / the
      SSR driver. *)
  val set_source : (string -> (string -> unit) -> unit) -> unit

  (** [resource ~key ?client_only ~fallback ~decode ()] — declare a typed resource.
      [key] identifies it in the seed; [decode] parses the JSON string; [fallback] is the
      value while loading. [~client_only] skips SSR (useful for purely client-local state). *)
  val resource : key:string -> ?client_only:bool -> fallback:'a -> decode:(string -> 'a) -> unit -> 'a t

  (** [string key ?fallback ?client_only ()] — a string resource (no decode needed). *)
  val string : string -> ?fallback:string -> ?client_only:bool -> unit -> string t

  (** [model codec key ?client_only ~fallback ()] — a TYPED resource over a {!Sift} codec: the
      one-liner over {!resource} that decodes the seeded / fetched JSON with {!Sift.decode_json}
      (relaxed-JSON decode + the model's full validation), SSR-seeded + refetchable like {!string} but
      yielding the typed ['a]. A malformed / invalid payload falls back to [fallback] (the resource never
      crashes the UI on foreign garbage). The [codec] is the SAME ['a Sift.t] the server's
      {!Sift.encode_json} produced — wire shape = model shape, no second serializer. *)
  val model : 'a Sift.t -> string -> ?client_only:bool -> fallback:'a -> unit -> 'a t

  (** {2 Co-located resources — the SERVER fetcher declared inline}

      {!string} / {!model} key a resource to a path, but the path's VALUE still lives elsewhere
      (server.ml): an SSR seed source AND a separate HTTP route, both keyed by a magic string — the
      data is invisible from the component. {!local} / {!model_local} kill that split: the component
      declares the server fetcher {b in the same file}, server-only, and the framework auto-registers
      BOTH the SSR seed source and the HTTP refetch route (path derived from the name, or [~path]). The
      app author wires nothing — the same fusion {!Pulse.publish} performs for a live publication.

      The fetcher is {!Server_only.fn}-wrapped, so it is leak-proof two ways: it has no {!Sift} (it can
      never be seeded — only the value it produces is), and the fur ppx leaves it out of the jsoo bundle
      (like a handler's [load]), with everything in the file that only it uses: a key, a helper, a module.
      Where the ppx cannot tell whose something is, the build stops. What it needs of another file belongs
      in one that the browser never gets, like a workflow. On the client {!local}/{!model_local} are just the
      seeded, refetchable resource reading the path. *)

  (** A SERVER-ONLY value: NO {!Sift}, so it can never be seeded — and the fur ppx replaces its body in
      the client build, so the wrapped server logic never links into the jsoo bundle. *)
  module Server_only : sig
    type 'a t

    (** [fn f] wraps a server fetcher [f] (run on the server to produce a resource's value). *)
    val fn : (unit -> 'a) -> 'a t
  end

  (** [local name ?path ~fallback fetch] — a STRING resource whose SERVER fetcher is declared INLINE.
      The served path is [~path] (verbatim) or ["/api/" ^ name] (a [name] already starting with ["/"] is
      taken as the path). Declaring it registers [fetch] as both the SSR seed source and the auto-mounted
      refetch route for that path; the returned resource reads the seed and refetches the path exactly
      like {!string}. On the client the ppx strips [fetch] — only the path crosses. "Local" names where
      the fetcher is declared, not where the value lives: for a component's local UI state (a counter, a
      toggle) use {!signal} instead. *)
  val local : string -> ?path:string -> fallback:string -> string Server_only.t -> string t

  (** [model_local codec name ?path ~fallback fetch] — the TYPED twin of {!local} over a {!Sift} codec:
      the inline server [fetch] yields an ['a], seeded with {!Sift.encode_json} and decoded back with
      {!Sift.decode_json} — typed end to end, no stringly key, no manual decode. The same codec drives
      the registered SSR seed and the mounted route, so wire shape = model shape on both surfaces. *)
  val model_local : 'a Sift.t -> string -> ?path:string -> fallback:'a -> 'a Server_only.t -> 'a t

  (** The CLIENT lowering of {!local}/{!model_local}, emitted by the fur ppx ([-data-client]) — NOT for
      userland. They take no fetcher (it is stripped) and skip the server-only registration, so a
      co-located resource compiles on the client to exactly the bare {!string}/{!model} over the derived
      path: zero client growth versus the un-co-located form. *)
  val local_client : string -> ?path:string -> fallback:string -> unit -> string t

  val model_local_client : 'a Sift.t -> string -> ?path:string -> fallback:'a -> unit -> 'a t

  (** {3 The registry the framework drains (not userland)} *)

  (** One registered co-located source: an opaque handle the framework's route mounter + SSR source
      read through {!src_produce} / {!src_is_json}. *)
  type local_src

  (** Run a source's inline fetcher and return its bytes (the seed value / the route body). *)
  val src_produce : local_src -> string

  (** [true] when the source's bytes are JSON ({!model_local}) — the auto-mounted route serves
      [application/json]; [false] is the plain-string {!local}, served [text/plain]. *)
  val src_is_json : local_src -> bool

  (** Derive the served path from a name + optional [~path] (the rule {!local}/{!model_local} use). *)
  val local_path : ?path:string -> string -> string

  (** All registered co-located sources as [(path, src)] pairs: each is one auto-mounted refetch route
      AND one SSR seed source. {!Fennec.serve} and the SSR driver drain this at boot. *)
  val local_sources : unit -> (string * local_src) list

  (** The source registered for a path, if any — the SSR driver's in-process source consults this. *)
  val local_source : string -> local_src option

  (** The current resolved value of a resource (the fallback while loading). *)
  val value : 'a t -> 'a

  (** [true] while the resource's first fetch is in flight. *)
  val loading : 'a t -> bool

  (** Trigger a fresh fetch of the resource's data (clears the cached value until resolved). *)
  val refetch : 'a t -> unit

  (** Render all seed values as the JavaScript of an inline [<script>] tag for fast-render hydration. *)
  val to_script : unit -> string
end

(** {1 CSRF} *)

(** The CSRF hidden field for a POST form, in any page — a static page, a form handler, or a live SPA:
    [<form method="post" action="/logout">{Fur.csrf_field ()}<button>"Sign out"</button></form>].
    The server renders the request's token (empty when the endpoint runs no [Paw.Csrf]); a hydrated
    page re-renders it in the browser from the token it was served with, so a single-page app posts
    plain forms (sign out, a settings page) like any server page. Only a page that renders the field
    mints a token: pages without forms start no session. *)
val csrf_field : unit -> vnode

(** The CSRF seam behind {!csrf_field}. *)
(** The flash — the one-line message a redirect carried to the page it lands on:
    [Handler.redirect ~flash:"Saved" conn "/dens/7"] then, in that page's view,
    [{match Fur.flash () with Some m -> <p class="flash">{text m}</p> | None -> <></>}]. Rails' rule:
    it is for exactly the next page, whichever renders it — a live page or a form page — and gone after
    (the server takes it out of the session as it renders; the browser shows it until the first
    navigation away). [None] without one. *)
val flash : unit -> string option

(** The alert — the flash's other slot, for what went wrong ("Not possible while it is pending"):
    [Handler.redirect ~alert:"…"], [Form.redirect ~alert:"…"]. Same lifetime as {!flash}; style it as
    an error. Never carry a message in the URL ([?error=…]): anyone could link your page saying
    anything. *)
val alert : unit -> string option

(** The {!flash} / {!alert} plumbing. *)
module Flash : sig
  (** Framework seam: how the server takes a slot (["flash"] | ["alert"]) of the current request's
      flash out of its session (installed by Fennec over Paw.Session). *)
  val set_provider : (string -> string option) -> unit

  (**/**)

  val seed_key : string
  val alert_seed_key : string
end

(** The token by which a form shows that it comes from a page of the app. *)
module Csrf : sig
  (** The body field the token posts as ([_csrf_token], Paw.Csrf's default). *)
  val field_name : string

  (** The current token: the request's on the server, the served page's in the browser. *)
  val token : unit -> string option

  (** Framework seam: how the server reads the current request's token (installed by Fennec over the
      Csrf paw; [None] without one). *)
  val set_provider : (unit -> string option) -> unit

  (** {!csrf_field}. *)
  val field : unit -> vnode

  (**/**)

  val seed_key : string
end

(** {1 Routing} *)

(** Pure route-pattern matching utilities, for custom routing logic or testing: the patterns of {!Router} and of Paw's
    routes. They may contain [:name] segments and a trailing [*name] splat; [*] alone is called ["*"]. *)
module Matcher : sig
  (** Captured path parameters: [(name, value)] pairs, each value as it is meant and not as an address writes it. *)
  type params = (string * string) list

  (** Split a URL path into non-empty segments, as they are written in it. Pure. *)
  val segments : string -> string list

  (** [match_one ~pattern path] — try one pattern against a path; [Some params] on match. *)
  val match_one : pattern:string -> string -> params option

  (** [find routes path] — find the first matching [(pattern, payload)] and return
      [(payload, captured_params)]. *)
  val find : (string * 'a) list -> string -> ('a * params) option

  (** Look up a named capture in a params list. *)
  val param : params -> string -> string option
end

(** {1 Refusals}

    The three refusals every layer answers alike — Meteor's [throw new Meteor.Error(…)], typed. Raise them
    from a workflow, a method, a form's submit, a page or a route ([Fennec.not_found ()] /
    [Pulse.not_found ()], [Fennec.forbidden why] / [Pulse.forbidden], [Fennec.invalid why] /
    [Pulse.invalid why]); never declare an app exception per workflow and map it by hand: *)

(** The record isn't there — or isn't there {e for the caller}: what you may not see reads exactly as
    what doesn't exist. A page render answers with the app's not-found page and a 404; a method with a
    ["404"] error; a route with a 404. *)
exception Missing

(** The caller may not do this; the reason is said to them. A 403 on a route or a render, a ["403"]
    method error; a form's submit re-renders the form with the reason above it. *)
exception Forbidden of string

(** The input can't be taken as given — a blank name, a taken email, a date that isn't one — and the
    reason is said to them, on [field] when it names one. A 422 on a route, a ["422"] method error; a
    form's submit re-renders the form with the reason beside [field] (or above the form). *)
exception Invalid of { field : string option; reason : string }

(** SPA client-side router: declares pages as pattern → render-thunk pairs, tracks the
    current path as a reactive signal, and renders the matching page at {!Router.outlet}.
    On the server the path is the request URL; in the browser it syncs with [window.location]
    via the History API.

    In generated Fur apps, route files such as [products/id_.mlx] become dynamic route patterns,
    typed path/link helpers, and mounted pages. Use the generated routes/paths for app navigation
    and {!param} / {!param_or} for captured segments. *)
module Router : sig
  (** A router instance. *)
  type t

  (** A page render function: [unit -> (unit -> vnode)] — called once on mount, returns the
      reactive render thunk. *)
  type page = unit -> (unit -> vnode)

  (** [make ?base ?not_found ()] — create a router. [base] is the URL prefix stripped from
      paths (useful for apps mounted at a sub-path). *)
  val make : ?base:string -> ?not_found:page -> unit -> t

  (** [page ?name pattern render t] — register a page for a URL pattern. Patterns may contain
      dynamic segments; generated route modules produce these registrations from the file tree. *)
  val page : ?name:string -> string -> page -> t -> t

  (** The router's base path prefix. *)
  val base : t -> string

  (** [relativize base path] — strip [base] from [path]. Pure. *)
  val relativize : string -> string -> string

  (** [absolutize base path] — prepend [base] to [path]. Pure. *)
  val absolutize : string -> string -> string

  (** The currently matched path as a reactive value (signals re-render on navigation). *)
  val current_path : t -> string

  (** Framework seam: install the params of a render the route table did not dispatch (the server's form
      handlers install their request's). An app never calls it. *)
  val set_params : t -> (string * string) list -> unit

  (** [set_path t target] — update the router's current path (and query) without a browser history push.
      [target] may carry a [?query] (and a [#fragment], ignored): routes match the path alone. *)
  val set_path : t -> string -> unit

  (** The current URL's query as decoded pairs (reactive). *)
  val query_params : t -> (string * string) list

  (** Decode a query string (["a=1&b=two+words&flag"]) into pairs: [%XX] escapes and ['+'] as space, a
      bare key binds to [""]. Pure. *)
  val parse_query : string -> (string * string) list

  (** [rendered_not_found t] — did the last {!outlet} render fall through to the not_found route (no
      registered pattern matched the current path)? The SSR driver reads this after rendering to return a
      404 status for an unmatched page instead of a soft-404 (200). Per-request on the server. *)
  val rendered_not_found : t -> bool

  (** [render_missing t] — the matched page raised {!Missing}: from now on this (per-render) router's
      outlet renders the not_found page in its place. The SSR driver calls it and renders again. *)
  val render_missing : t -> unit

  (** [handles t href] — is [href] (an absolute path; query and hash ignored) one of this app's routes?
      The client router navigates in place only to these: a link to anything else on the host — a
      server-rendered form, a handler page, another app — is a full page load, so an SPA can share its
      host with server pages and link to them with a plain [<a href>]. *)
  val handles : t -> string -> bool

  (** [mark_not_found ()] — a MATCHED page declares itself a miss (e.g. [/post/:slug] where the slug has
      no article), so the SSR driver returns a real 404 rather than a soft-200. Sets the active router's
      flag; call it on every render pass where the record is absent (alongside rendering the not-found
      view). *)
  val mark_not_found : unit -> unit

  (** [build t name params] — reverse routing: the relative path of the route named [name], its
      [:segment]s filled from [params], each as a name of its own whatever is in it. *)
  val build : t -> string -> (string * string) list -> string

  (** [href t name params] — {!build}, prefixed with the app's mount base: a link to a named route.
      For a query string use {!Fur.Url.with_query}. *)
  val href : t -> string -> (string * string) list -> string

  (** [at base pattern params] — the path of a pattern below [base], its holes filled from [params]: what the generated
      typed path helpers are made of. *)
  val at : string -> string -> (string * string) list -> string

  (** [path t fmt ...] — build an in-app path using a format string, see {!p}. *)
  val path : t -> ('a, unit, string) format -> 'a

  (** [ext fmt ...] — build a raw URL (external or absolute) without the router's base. *)
  val ext : ('a, unit, string) format -> 'a

  (** Programmatic navigation: push to the browser history and re-render — or, for a path this app has
      no page for (a server form page, another app, a real 404), a full page load, the same rule a
      clicked link follows. *)
  val navigate : string -> unit

  (** [sync_path path] — record a path change that already happened (e.g. after
      [history.replaceState]) without triggering a navigate side-effect. *)
  val sync_path : string -> unit

  (** Render the currently active page at this router's outlet slot. *)
  val outlet : t -> vnode

  (** Activate this router as the application-level current router (per-request: stored in the render
      context, so concurrent server renders don't share it). *)
  val activate : t -> unit

  (** The currently active router (set via {!activate}). *)
  val current : unit -> t

  (** A per-request copy of [t] for a SERVER render — same routes, but its own path signal + params, so
      concurrent requests to one app never share the current path. The SSR driver activates the clone. *)
  val clone_for_render : t -> t

  (** Look up a named segment from the currently matched route, see {!val:param}. *)
  val param : string -> string option

  (** [param_or name default] — param with a fallback string. *)
  val param_or : string -> string -> string
end

(** {1 Ambient router helpers} *)

(** [p fmt ...] — build an in-app typed path using the active router's base: [<a href=(p "/tags/%s?page=%d" tag 2)>]. What is
    put in is escaped, so a tag called ["AC/DC"] has its page at [/tags/AC%2FDC], and {!param} gives ["AC/DC"] there; in
    the rest of a catch-all page a slash parts two names. A path that no page of the app takes is a [Failure], so a typo is
    seen at once. *)
val p : ('a, unit, string) format -> 'a

(** [ext fmt ...] — build a raw URL (including external ones) without the active router's base. *)
val ext : ('a, unit, string) format -> 'a

(** [href name params] — a link to the route named [name], its [:segment]s filled from [params]
    (reverse routing, active router). For a query string use {!Url.with_query}. *)
val href : string -> (string * string) list -> string

(** Look up a named segment from the currently matched route, using the active router. It is the name as it is meant, on the
    server and in the browser: ["gr\195\188n"] of [/tags/gr%C3%BCn]. In the rest of a catch-all page, ["*"], a slash parts two
    names, and one that belongs to a name stays [%2F]. *)
val param : string -> string option

(** [param_or name default] — param with a fallback, using the active router. *)
val param_or : string -> string -> string

(** [query "page"] — a search param of the current URL ([?page=2] → [Some "2"]), decoded. Isomorphic:
    the request's query during SSR, [location.search] in the browser — so the first client render
    matches the server's — and reactive: a navigation that changes it re-renders what read it. React
    Router's [useSearchParams().get]; Paw's [Conn.query] on the server side. Read a URL query parameter
    in any view — a page, a component, or a form handler's view alike. *)
val query : string -> string option

(** Every search param of the current URL, decoded, in order (reactive, isomorphic — see {!query}). *)
val query_params : unit -> (string * string) list

(** Read the current URL path in any view — a page, a component, a layout: ["/dens/7"], absolute (the
    app's base included), without its query, and in the one form of [Paw.Conn.path] (["/dens/7/"] is
    ["/dens/7"], too). Isomorphic and reactive like {!query}: the request's path during SSR,
    [location.pathname] in the browser, and a navigation re-renders what read it. React Router's
    [useLocation().pathname] — what a nav bar reads to highlight the active link (the section you're in). *)
val pathname : unit -> string

(** Go to a path from code, like a clicked link: [navigate ("/p/" ^ id)]. A page of this app renders in
    place; any other path on the host (a server form page, another app) is a full page load. *)
val navigate : string -> unit

(** [sync_path path] — record a path change without a navigate side-effect. *)
val sync_path : string -> unit

(** Render the currently active page at the active router's outlet. *)
val outlet : unit -> vnode

(** [not_found ()] — a matched page declares itself a miss (a DB-backed detail page whose record is
    absent), so the SSR driver returns a real 404. Call it in the same branch that renders the
    not-found view. Ambient shortcut for {!Router.mark_not_found}. *)
val not_found : unit -> unit

(** {1 Document shell} *)

(** SSR document shell composition: takes a context record (collected by {!Head}, {!Data},
    and the app render) and emits the structural vnodes for a full HTML document. *)
(** {1 Islands}

    Partial hydration for server-rendered pages: hydrate a component in the browser while the rest of
    the page stays static HTML. A {b static} app's document loads no app bundle, so
    its pages are plain HTML; only the {e islands} on a page hydrate, each on its own from its own
    props. A page with no island ships no JavaScript at all.

    {[
      (* web/components/oracle.mlx — any component becomes an island by declaring it *)
      type t = { deck : string list } [@@deriving model]
      let make (p : t) () = let picked = signal "" in <form>…</form>
      let island = Island.v __FILE__ codec make

      (* web/components/blend_builder.mlx — no props *)
      let make () = …
      let island = Island.plain __FILE__ make

      (* any page: the attributes ARE the props record (a missing/unknown field is a compile error) *)
      <Oracle.island deck=(deck) />
      <Blend_builder.island />                 (* a plain island *)
      <Echo.island props=(v) />                (* a whole, non-record props value *)

      (* the same, spelled out — what the ppx lowers the element to *)
      {Island.render Oracle.island { deck }}

      (* every document's script slot: for a static app's page, the islands bundle only when it used one *)
      <body>{Doc.outlet ctx}{Doc.scripts ctx}</body>
    ]}

    The server wraps the view in a [<fennec-island>] marker (name + props JSON through the props
    model's Sift codec, [display:contents]); [fennec] generates ONE islands bundle from every island
    in [web/components] and serves it at {!Island.bundle}. In a regular (SPA) app the marker is just an
    element the whole-page hydration walks through — an island works in both. *)
module Island : sig
  (** An island over props ['p]: its name (from its file), the props codec, the view. *)
  type 'p t

  (** An island with its props type hidden — what the islands bundle registers. *)
  type packed = Packed : 'p t -> packed

  (** [v __FILE__ codec make] — declare the component (its [make (p : props) ()]) an island; the
      name is the file's basename, so it is unique per component and matches on both sides. *)
  val v : string -> 'p Sift.t -> ('p -> unit -> unit -> vnode) -> 'p t

  (** [plain __FILE__ make] — an island with no props (its [make ()]). *)
  val plain : string -> (unit -> unit -> vnode) -> unit t

  val name : 'p t -> string
  val pack : 'p t -> packed

  (** [render island props] — the SSR'd view inside its hydration marker. *)
  val render : 'p t -> 'p -> vnode

  (** Did the current render use an island? (per request on the server) *)
  val used : unit -> bool

  (** Where the islands bundle is served: ["/_apps/fennec_islands/main.js"]. *)
  val bundle : string

  (**/**)
  val view : 'p t -> 'p -> vnode
  val decode : 'p t -> string -> ('p, Sift.error list) result
end

(** The parts of the HTML document around a page, for the app's document shell. *)
module Doc : sig
  (** The collected SSR context for one render pass. [bundle]: the JavaScript the page boots ([""] = none);
      [islands]: the page rendered at least one island. *)
  type ctx = { head : string; lang : string; data : string; body : string; styles : string; client_js : string; bundle : string; islands : bool }

  (** Emit the [<head>] vnode from the context's pre-rendered head string. *)
  val head : ctx -> vnode

  (** The page's language ({!Head.lang}), else [default] (["en"]) — for the shell's
      [<html lang={Doc.lang ctx}>], so a multilingual site declares the language where it knows it: in
      the page. *)
  val lang : ?default:string -> ctx -> string

  (** Emit the stylesheet [<link>] tags from the context. *)
  val styles : ctx -> vnode

  (** Emit the app body [<div>] (or whatever the document root is). *)
  val outlet : ctx -> vnode

  (** The page's JavaScript — the one slot every document writes, last in [<body>]. A SPA page: the
      hydration seed + its bundle. A static page or a form handler's: nothing, unless it rendered an
      island (then the seed + the islands bundle). So [let static = true] is the one switch; the
      document never changes. *)
  val scripts : ctx -> vnode
end

(** {1 Mount} *)

(** An app mounted at a URL base: its root render thunk, its router, and its document shell.
    The code generator emits a list of these for multi-app pages. *)
type mount = {
  base : string;
  root : unit -> (unit -> vnode);
  router : Router.t;
  document : Doc.ctx -> vnode;
  app : string;  (** its [web/apps/<app>] name *)
  static : bool;  (** [let static = true] in its [main.mlx]: no app bundle *)
}

(** The JavaScript a page of this app boots: [/_apps/<app>/main.js], or [""] for a static app. *)
val mount_bundle : mount -> string

(** The app that a path belongs to: of the mounts whose base it is at or below, the one with the longest. *)
val mount_of : mount list -> string -> mount option

(** {1 Reconciler} *)

(** Abstract DOM backend for the reconciler. The browser implementation wraps the real DOM
    API; the SSR implementation is inert (rendering uses {!to_html}). Implement this to target
    a custom or test DOM. *)
module type BACKEND = sig
  (** The DOM node type. *)
  type node

  val create_text : string -> node
  val create_element : string -> node

  (** An element in the SVG namespace — used for [<svg>] and everything inside it, so an inline chart a
      re-render adds draws instead of becoming an unknown HTML element. *)
  val create_svg_element : string -> node

  (** Are [node]'s children SVG? (an SVG-namespace element other than [<foreignObject>]) *)
  val svg_parent : node -> bool

  val get_text : node -> string
  val set_text : node -> string -> unit
  val get_attr : node -> string -> string option
  val set_attr : node -> string -> string -> unit
  val remove_attr : node -> string -> unit
  val set_prop : node -> string -> string -> unit
  val get_prop : node -> string -> string
  val append : node -> node -> unit

  (** [insert_before parent child ref] inserts [child] before [ref] (or appends when [ref] is
      [None]) — the DOM [insertBefore]. Used by keyed reconciliation to move only out-of-position
      nodes instead of re-appending every child. *)
  val insert_before : node -> node -> node option -> unit

  val remove : node -> node -> unit
  val replace : node -> node -> node -> unit
  val parent : node -> node option
  val listen : node -> string -> (unit -> unit) ref -> unit
  val child : node -> int -> node option
  val first_child : node -> node option

  (** The tag name of an element node, LOWERCASED ([Some "div"]); [None] for a non-element such as
      a text or comment node. Used by hydration to detect SSR/CSR drift before adopting a node. *)
  val node_tag : node -> string option

  (** [true] when the node is a text node. Used by hydration to validate a {!text} vnode's adoptee. *)
  val is_text : node -> bool
end

(** The virtual DOM reconciler parameterized over a {!BACKEND}. Diffs the previous vnode
    tree against the new one and applies the minimal set of DOM mutations. *)
module Reconcile : functor (B : BACKEND) -> sig
  (** [mount_root node render] — attach a reactive render loop at [node]. [render] is called
      once; its result is re-evaluated on signal changes and diffed against the previous tree. *)
  val mount_root : B.node -> (unit -> vnode) -> unit

  (** Like {!mount_root}, but returns a disposer. Calling it stops the root render effect (so a
      later signal write never re-renders this tree) and unmounts the whole tree — running every
      mounted component's {!on_cleanup} callbacks and disposing its nested {!watch}/effect
      subscriptions. Idempotent. Use when an embedder owns a sub-tree's lifetime and must tear it
      down deterministically; {!mount_root} is this with the handle dropped. *)
  val mount_root_disposable : B.node -> (unit -> vnode) -> (unit -> unit)
end
