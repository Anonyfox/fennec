(* The DSL + runner instantiated against a real browser (the CDP backend). This is the
   module you open to write tests: [Live.test "…" @@ fun page -> page |> goto … |> click …].
   The identical surface, instantiated with the in-memory fake, is what the unit tests
   drive — so behaviour proven there is the behaviour you get here. *)
include Driver.Make (Cdp_backend)
include Fennec_hunt_text

(* Wait for the Fur client to finish hydrating: [window.__fur_hydrated] is set by the runtime once the page
   is interactive (signals live, event handlers attached, the DDP socket open). Every Fennec browser suite
   needs this right after the first {!goto} of an app page — so it lives here, once, rather than being
   redefined at the top of each test file. *)
let hydrated p = wait_for ~descr:"hydration" "window.__fur_hydrated === true" p
