(** The page DSL + test runner, parameterised over a {!Backend.S}.

    {!Make} instantiates the DSL against any backend; {!Live} is the ready-to-use
    instantiation against a real browser. Every step has shape [page -> page] so tests read
    as a pipe, and every step records itself into the page's trace (label, ok/fail,
    duration). When a step's condition can't be met within the timeout the step is marked
    failed with its {!Backend.Diag.t} and the pipe short-circuits ({!exception:S.Step_failed});
    the runner turns the trace + diagnostic into a {!Failure.t}. So a failure explains itself
    completely — which test, which step, what the page looked like, and how to re-run.

    In practice you don't instantiate {!Make} yourself: open the ready-made {!Fennec_hunt.Live}
    (it is [Make] over the CDP backend) and write a [let%browser] that pipes a [page]:
    {[
      open Fennec_hunt.Live

      let%browser "counter increments" = fun page ->
        page
        |> goto "/"
        |> click ".cbtn.inc"
        |> expect_text ".count" "1"
        |> ignore
    ]} *)

(** Instantiate the DSL + runner for a backend. The result is the page DSL and the test
    runner specialised to [B]. *)
module Make (B : Backend.S) : sig
  (** The backend this DSL drives. *)
  type backend = B.t

  (** The pipeline context, threaded through every step. You receive one inside a test body
      and pipe it onward; the fields are internal plumbing (the timeout and base URL aside)
      — construct one yourself only when driving the runner by hand. *)
  type page = {
    backend : backend;
    now : unit -> float;            (** clock for per-step timing in the trace *)
    base_url : string;              (** prepended to a leading-['/'] path in {!goto} *)
    endpoints : (string * string) list; (** name→url of the app's forced endpoint ports, for [goto ~endpoint] *)
    scope : string;                 (** selector prefix from enclosing {!within} blocks *)
    who : string;                   (** the user this page is, in a multi-page test ({!another}); "" = the first *)
    timeout : float;                (** per-step wait budget, seconds *)
    trace : Failure.step list ref;  (** executed steps, most-recent first *)
  }

  (** Raised internally by a failed step to short-circuit the pipe; the runner catches it.
      A test body normally never sees it. *)
  exception Step_failed

  (** {2 Navigation} *)

  (** Go to a path (a leading ['/'] is resolved against {!page.base_url}) or an absolute URL, and wait for
      the load event.

      [~endpoint] targets an app endpoint BY NAME — its own forced port, resolved from the harness's
      endpoint map ({!page.endpoints}) — so a multi-endpoint app's other surface is one call away with
      no virtual host and no Host header: [goto ~endpoint:"desk" "/new"]. An unknown name fails the step
      (listing the known ones). Available when run under [fennec test]; empty otherwise.

      [~host] instead retargets a leading-['/'] path at a different virtual host — it swaps the hostname
      in the base (keeping scheme + port), the browser twin of the http cut's [~host]:
      [goto ~host:"admin.localhost" "/login"]. The two compose (endpoint picks the server, host rewrites
      its authority) but are normally used alone. *)
  val goto : ?host:string -> ?endpoint:string -> string -> page -> page

  (** A second, fully ISOLATED page for the same test — another user: its own browser context
      (cookies, storage, socket), the same target and timeout, torn down with the test. It shares
      the test's trace, so a failure report shows both users' steps interleaved in order — each of
      this page's steps labelled with [~name] (default ["page 2"]). The two-user proof a realtime app
      needs:
      {[
        let%browser "a message from one fox appears for the other" = fun fennec ->
          let vulpes = another ~name:"vulpes" fennec in
          fennec |> goto "/" |> hydrated |> sign_up "fennec";
          vulpes |> goto "/" |> hydrated |> sign_up "vulpes";
          fennec |> type_enter ".composer input" "yip!" |> ignore;
          vulpes |> expect_text ".feed" "yip!" |> ignore
      ]} *)
  val another : ?name:string -> page -> page

  (** {2 Actions} — each first waits for its precondition (actionable / present), so there
      is no separate "wait then act"; the wait and the act are one recorded step. *)

  val click : string -> page -> page

  (** [fill selector value] — type [value] into a field; on a [<select>], pick the option whose value — or
      else visible label, as a person picks — is [value]. No such option fails the step, listing them. *)
  val fill : string -> string -> page -> page

  (** [press selector key] — focus the element and press [key] as a person would, through the
      browser's real input pipeline: ["Enter"], ["Tab"], ["Escape"], ["Space"] / [" "], ["Backspace"],
      ["Delete"], the arrows (["ArrowUp"] …), ["Home"] / ["End"] / ["PageUp"] / ["PageDown"], or one
      character. The browser's default actions follow — Enter activates a focused button and submits
      its form, Space toggles a checkbox, a character is typed — exactly as for a keyboard user. *)
  val press : string -> string -> page -> page

  (** Upload a file in a browser test: [upload selector ~filename ?content_type data] attaches it to the
      [<input type=file>] at [selector], as if the user picked it (then submit its form as usual). Waits
      for the input to be present, not visible: a styled upload button usually hides the real input.
      {[ page |> upload "input[name=cv]" ~filename:"cv.pdf" ~content_type:"application/pdf" pdf_bytes ]} *)
  val upload : string -> filename:string -> ?content_type:string -> string -> page -> page

  (** Drag and drop in a browser test: [drag source target] picks up the element at [source] and drops
      it on [target] — the HTML drag-and-drop events a user's drag fires ([dragstart], [dragenter],
      [dragover], [drop], [dragend]) sharing one [DataTransfer], so what the page puts in on dragstart
      ({!Fur.set_drag_data}) is what its drop handler reads. Waits for the source to be actionable and
      the target to be visible.
      {[ page |> drag "[data-card=dig]" "[data-column=done]" |> expect_text "[data-column=done]" "Dig" ]} *)
  val drag : string -> string -> page -> page

  (** [type_enter selector value]: {!fill} then {!press} ["Enter"]. *)
  val type_enter : string -> string -> page -> page

  (** {2 Scoping} *)

  (** [within selector f] runs [f] with every selector inside it prefixed by [selector], then
      returns the original page — so a block of steps can be scoped to a region. *)
  val within : string -> (page -> 'a) -> page -> page

  (** {2 Waits / web-first assertions} — block until the condition holds or the step times
      out (then the step fails). [expect_*] and [wait_*] are the same primitive. Because they auto-wait,
      a [click] that triggers a signal write followed by [expect_text] always sees the SETTLED DOM: Fur
      flushes reactive re-renders on a microtask and the web-first assertion polls right past it, so a
      browser test never sleeps or manually flushes. (Only a RAW [expect_js] / eval read taken in the
      very same tick as a write can catch pre-flush state — use an [expect_*] there, not a bare read.) *)

  val wait_visible : string -> page -> page
  val wait_hidden : string -> page -> page
  val expect_visible : string -> page -> page
  val expect_hidden : string -> page -> page

  (** matches \>= 1 element *)
  val expect_present : string -> page -> page

  (** matches 0 elements *)
  val expect_detached : string -> page -> page

  (** [expect_text selector substring]: the element's text contains [substring]. *)
  val expect_text : string -> string -> page -> page

  (** [expect_value selector value]: an input's [value] equals [value]. *)
  val expect_value : string -> string -> page -> page

  (** [expect_checked selector] / [expect_unchecked selector]: the element's [checked] PROPERTY (a
      checkbox/radio's live state — NOT the HTML attribute) is [true] / [false]. *)
  val expect_checked : string -> page -> page

  val expect_unchecked : string -> page -> page

  (** [expect_attr selector name value]: the attribute equals [value]. *)
  val expect_attr : string -> string -> string -> page -> page

  (** [expect_count selector n]: [querySelectorAll] length equals [n]. *)
  val expect_count : string -> int -> page -> page

  (** URL ([pathname + search]) contains the substring. *)
  val expect_url : string -> page -> page

  (** A synchronous boolean JS expression becomes true. [descr] labels the step in a trace. *)
  val expect_js : ?descr:string -> string -> page -> page

  (** Alias of {!expect_js}, read as a wait rather than an assertion. *)
  val wait_for : ?descr:string -> string -> page -> page

  (** {2 Reads} — pipe terminals: they take a page and return a value (not a page). A read
      that needs the element first waits for it to be present. *)

  val read_text : string -> page -> string
  val read_count : string -> page -> int
  val read_value : string -> page -> string option

  (** [read_attr selector name] *)
  val read_attr : string -> string -> page -> string option

  val read_url : page -> string

  (** {2 Escape hatches} — run arbitrary JS (awaiting promises). For an assertion on JS use
      {!expect_js}; these are best-effort. *)

  (** run JS for its side effect, keep piping *)
  val eval : string -> page -> page

  (** run JS and return its value as a string *)
  val eval_get : string -> page -> string

  (** {2 The runner} *)

  (** A registered test: a name, the source file it came from (for [--only-file]; ["" ] if
      registered by hand), and a body that drives a page. *)
  type test = { name : string; file : string; body : page -> unit }

  (** Register a test (it runs when the suite runs). Prefer [let%browser]; this is the no-ppx form. *)
  val test : string -> (page -> unit) -> unit

  (** ppx-generated registration (with the source file, for [--only-file]); prefer {!test} by hand. *)
  val test_loc : name:string -> file:string -> (page -> unit) -> unit

  (** All registered tests, in registration order. *)
  val registered : unit -> test list

  (** The outcome of a single test. Equal to {!Reporter.outcome}. *)
  type outcome = Reporter.outcome = Passed | Failed_assert | Errored | Timed_out

  (** A finished test's result. Equal to {!Reporter.result}. *)
  type result = Reporter.result = { name : string; outcome : outcome; ms : float; failure : Failure.t option }

  (** The whole run's tally. Equal to {!Reporter.summary}. *)
  type report = Reporter.summary = { results : result list; passed : int; failed : int }

  (** Runner configuration. *)
  type config = {
    jobs : int;            (** max tests in flight at once (ignored when [bail]) *)
    retries : int;         (** re-run a failing test up to this many times *)
    bail : bool;           (** stop the whole run on the first failure *)
    grep : string option;  (** run only tests whose name contains this substring *)
    only_file : string option;  (** run only tests registered from this source file (basename match) *)
    base_url : string;     (** {!page.base_url} for every test *)
    endpoints : (string * string) list; (** {!page.endpoints} for every test — name→url endpoint map *)
    step_timeout : float;  (** per-step wait budget, seconds *)
    test_timeout : float;  (** per-test wall-clock budget, seconds *)
    screenshot_dir : string option;  (** [Some dir] → write [<dir>/<test>.png] on failure; [None] → off *)
  }

  (** [jobs=1, retries=0, bail=false, grep=None, only_file=None, base_url="", endpoints=[],
      step_timeout=5, test_timeout=30, screenshot_dir=None]. *)
  val default_config : config

  (** Filter tests by [config.only_file] then [config.grep] (identity when both are [None]). *)
  val select : config -> test list -> test list

  (** Run [tests] and return the tally. [provision backend_k] must call [backend_k] with a
      fresh, isolated backend and clean it up afterwards (e.g. a browser context per test);
      [clock] drives timeouts and timing; [reporter], if given, receives live events. *)
  val run :
    ?reporter:Reporter.t ->
    clock:_ Eio.Time.clock ->
    config:config ->
    provision:((backend -> unit) -> unit) ->
    test list ->
    report

  (** The copy-pasteable command to re-run one test by name: the prefix is [FENNEC_HUNT_RERUN]
      if set (a wrapper script exports it), else the executable's basename, followed by
      [--grep <name>] with the name shell-quoted. *)
  val rerun_for : string -> string
end
