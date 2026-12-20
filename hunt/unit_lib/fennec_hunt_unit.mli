(** Inline unit tests — the third hunt layer (alongside Http and Browser).

    {b With the ppx} ([fennec-hunt.ppx]) — the headline form:
    {[
      let%test "addition" = 1 + 1 = 2

      let%test_unit "decode round-trips" =
        Fennec_hunt.Unit.check_eq "decoded" ~expected:"a b" ~got:(percent_decode "a%20b")
    ]}

    {b Without the ppx}, register the same tests explicitly:
    {[
      let () = Fennec_hunt.Unit.test "addition" (fun () -> 1 + 1 = 2)
      let () = exit (Fennec_hunt.Unit.run ())
    ]}

    Tests register as module-init side effects; {!run} executes them, reports via the shared
    {!Reporter} caps, and returns an exit code. One runner per library, parallelised by dune
    across libraries. In production builds the ppx {b drops test bodies to [()]}, so there is
    zero runtime cost — no closures, no strings, no registration calls. *)

(** {2 Registration (called by user code or ppx-generated code)} *)

(** Register a boolean test. Fails if the body returns [false]. *)
val test : string -> (unit -> bool) -> unit

(** Register a unit test. Fails if the body raises. *)
val test_unit : string -> (unit -> unit) -> unit

(** Register a boolean test with source location (ppx-generated; prefer {!test} by hand). *)
val test_loc : ?library:string -> name:string -> file:string -> line:int -> (unit -> bool) -> unit

(** Register a unit test with source location (ppx-generated). *)
val test_unit_loc : ?library:string -> name:string -> file:string -> line:int -> (unit -> unit) -> unit

(** {2 Assertion helpers (for use inside [test_unit] / [let%test_unit] bodies)} *)

(** [check name cond] — fails with [name] if [cond] is [false]. *)
val check : string -> bool -> unit

(** [check_eq name ~expected ~got] — fails with an expected/got diff. Both values are
    converted to strings by the caller (the ppx can insert [string_of_*] or a generic
    [Printexc.to_string] for polymorphic values). *)
val check_eq : string -> expected:string -> got:string -> unit

(** {2 Test helpers} *)

(** [contains html "<h1>"], [count_of], [index_of], [all_after], [url_encode] — reading a rendered
    page or body the way a test does; see {!Fennec_hunt_text}. *)
include module type of Fennec_hunt_text

(** {2 Execution} *)

(** Library owning a Dune-generated inline runner source file. *)
val inline_library : string -> string option

(** Run every registered test. Returns [0] if all passed, [1] otherwise. Filters by
    [--grep] from [Sys.argv] (substring match on the test name, same semantics as
    {!Http} and {!Live}).

    Dune-generated runners pass their owning library: they run the tests its PPX registered, plus
    unowned ones. A handwritten runner (a [test/] executable) omits [library] and runs ONLY the
    unowned tests — its own; the inline tests of the libraries it links belong to those libraries'
    runners, so they never run twice. [roots] selects tests by source path fragment instead.

    {b Output}: failures and a one-line summary (count, total ms, the three slowest);
    [--verbose] or [FENNEC_TEST_VERBOSE=1] lists every test.

    {b Budgets}: each library-owned inline test (unit caliber) must finish within
    [FENNEC_TEST_BUDGET_MS] (default 50 ms) of its OWN time — wall clock minus the time it waited
    runnable for a CPU other processes held. A test needing more tags its name with a reason:
    ["… [budget 300ms: a real corpus]"]; unowned tests (a [test/] executable's) are budgeted only
    by such a tag. A passing test over budget runs once more, alone, and is judged by its faster run. *)
val run : ?library:string -> ?roots:string list -> unit -> int

(** How many tests are registered (for diagnostics / dry-run). *)
val count : unit -> int
