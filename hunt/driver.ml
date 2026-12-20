(* The page DSL + test runner, over a page {!Backend.S}. Instantiated with the real CDP
   backend for live runs ([Live]) and with an in-memory fake for unit tests.

   Every step is [page -> page] for piping, and every step RECORDS itself into the page's
   trace (label, ok/fail, duration). When a step's condition can't be met, the step is
   marked failed with its {!Backend.Diag} and the pipe short-circuits; the runner turns the
   trace + diagnostic into a {!Failure} report (which test, which step, what the page looked
   like, why it matters, how to re-run). So a failure explains itself completely. *)

module Make (B : Backend.S) = struct
  module Cond = Backend.Cond
  module Diag = Backend.Diag

  type backend = B.t

  type page = {
    backend : backend;
    now : unit -> float;        (* for per-step timing in the trace *)
    base_url : string;          (* prepended to a leading-'/' path in [goto] *)
    endpoints : (string * string) list; (* name→url of the app's forced endpoint ports, for [goto ~endpoint] *)
    scope : string;             (* selector prefix from enclosing [within] blocks *)
    who : string;               (* the user this page is in a multi-page test ([another]); "" = the first *)
    timeout : float;            (* per-step wait budget, seconds *)
    trace : Failure.step list ref; (* executed steps, most-recent first (reversed) *)
  }

  exception Step_failed

  let scoped p sel = if p.scope = "" then sel else p.scope ^ " " ^ sel
  (* labels quote selectors and clip long values, so a trace line stays one readable row *)
  let q s = "\"" ^ s ^ "\""
  let trunc n s = if String.length s <= n then s else String.sub s 0 (max 0 (n - 1)) ^ "..."

  let set_head p f = match !(p.trace) with hd :: tl -> p.trace := f hd :: tl | [] -> ()

  (* run one step: append a Running entry, time it, mark Ok or Failed(+diag) — on failure,
     short-circuit the pipe. [run] returns the backend's (unit, Diag) result. *)
  let record p ?cond ~label (run : unit -> (unit, Diag.t) result) : page =
    let label = if p.who = "" then label else p.who ^ " › " ^ label in
    let idx = List.length !(p.trace) + 1 in
    p.trace := { Failure.index = idx; label; status = Failure.Running; ms = 0.0 } :: !(p.trace);
    let t0 = p.now () in
    match run () with
    | Ok () -> set_head p (fun s -> { s with Failure.status = Failure.Ok; ms = (p.now () -. t0) *. 1000.0 }); p
    | Error d -> set_head p (fun s -> { s with Failure.status = Failure.Failed (cond, d); ms = (p.now () -. t0) *. 1000.0 }); raise Step_failed

  let wait_cond p ?cond ~label c = record p ?cond:(Some (match cond with Some x -> x | None -> c)) ~label (fun () -> B.wait p.backend c ~timeout:p.timeout)

  (* ---- navigation ---- *)

  (* swap the hostname in a [scheme://host[:port][/…]] URL, keeping scheme + port — the browser twin of the
     http cut's [~host] (virtual-host testing). *.localhost resolves to loopback in Chrome and Paw matches
     the Host minus its port, so a host-routed app's second endpoint is reachable without hand-splicing. *)
  let with_host base host =
    let sep = "://" in
    let n = String.length base and sn = String.length sep in
    let rec find i = if i + sn > n then -1 else if String.sub base i sn = sep then i else find (i + 1) in
    match find 0 with
    | -1 -> base
    | i ->
      let auth = i + sn in
      let rec host_end j = if j >= n then j else match base.[j] with ':' | '/' -> j | _ -> host_end (j + 1) in
      let he = host_end auth in
      String.sub base 0 auth ^ host ^ String.sub base he (n - he)

  (* [~endpoint] targets an app endpoint BY NAME — its own forced port, resolved from the harness's
     endpoint map (so no virtual-host splicing, no Host header). [~host] rewrites the hostname of
     whatever base is in play. They compose (endpoint picks the server, host rewrites its authority)
     but are normally used alone. An unknown [~endpoint] fails the step with the known names, rather
     than navigating somewhere confusing. *)
  let another ?(name = "page 2") p =
    let made = ref None in
    let p' = { p with who = name; scope = "" } in
    ignore
      (record p' ~label:"another page (a second, isolated user)" (fun () ->
           match B.sibling p.backend with
           | b -> made := Some b; Ok ()
           | exception e -> Error (Diag.make (Diag.Backend_error (Printexc.to_string e)))));
    match !made with Some backend -> { p' with backend } | None -> raise Step_failed

  let goto ?host ?endpoint path p =
    (* resolve the base: [~endpoint] names a target port (via the shared resolver, which owns the
       unknown-name diagnostic); else the page's base_url. [~host] then rewrites its hostname. *)
    match (match endpoint with None -> Ok p.base_url | Some name -> Test_proto.resolve_endpoint p.endpoints name) with
    | Error msg ->
      record p ~label:(Printf.sprintf "goto ~endpoint:%s %s" (q (Option.value endpoint ~default:"")) (q path))
        (fun () -> Error (Diag.make (Diag.Backend_error msg)))
    | Ok eb ->
      let base = match host with None -> eb | Some h -> with_host eb h in
      let url = if String.length path > 0 && path.[0] = '/' then base ^ path else path in
      let shown = match (endpoint, host) with Some e, _ -> "@" ^ e ^ path | None, Some h -> h ^ path | None, None -> path in
      record p ~label:(Printf.sprintf "goto %s" (q shown)) (fun () -> B.navigate p.backend ~url ~timeout:p.timeout)

  (* ---- actions: wait for the precondition, then act (both inside one trace step) ---- *)
  let click sel p =
    let s = scoped p sel in
    record p ~cond:(Cond.Actionable s) ~label:(Printf.sprintf "click %s" (q s)) (fun () ->
        match B.wait p.backend (Cond.Actionable s) ~timeout:p.timeout with
        | Ok () -> B.click p.backend ~selector:s; Ok ()
        | Error _ as e -> e)
  let fill sel v p =
    let s = scoped p sel in
    record p ~cond:(Cond.Actionable s) ~label:(Printf.sprintf "fill %s %s" (q s) (q (trunc 40 v))) (fun () ->
        match B.wait p.backend (Cond.Actionable s) ~timeout:p.timeout with
        | Ok () -> B.fill p.backend ~selector:s ~value:v; Ok ()
        | Error _ as e -> e)
  let press sel key p =
    let s = scoped p sel in
    record p ~cond:(Cond.Present s) ~label:(Printf.sprintf "press %s %s" (q s) (q key)) (fun () ->
        match B.wait p.backend (Cond.Present s) ~timeout:p.timeout with
        | Ok () -> B.press p.backend ~selector:s ~key; Ok ()
        | Error _ as e -> e)
  let upload sel ~filename ?(content_type = "application/octet-stream") data p =
    let s = scoped p sel in
    record p ~cond:(Cond.Present s)
      ~label:(Printf.sprintf "upload %s %s (%d bytes)" (q s) (q filename) (String.length data)) (fun () ->
        match B.wait p.backend (Cond.Present s) ~timeout:p.timeout with
        | Ok () -> B.upload p.backend ~selector:s ~filename ~content_type ~data; Ok ()
        | Error _ as e -> e)
  let drag src dst p =
    let s = scoped p src and d = scoped p dst in
    record p ~cond:(Cond.Actionable s) ~label:(Printf.sprintf "drag %s onto %s" (q s) (q d)) (fun () ->
        match B.wait p.backend (Cond.Actionable s) ~timeout:p.timeout with
        | Error _ as e -> e
        | Ok () -> (
          match B.wait p.backend (Cond.Visible d) ~timeout:p.timeout with
          | Ok () -> B.drag p.backend ~source:s ~target:d; Ok ()
          | Error _ as e -> e))
  let type_enter sel v p = p |> fill sel v |> press sel "Enter"

  (* ---- scoping ---- *)
  let within sel f p = ignore (f { p with scope = scoped p sel }); p

  (* ---- waits / web-first assertions ---- *)
  let wait_visible sel p = let s = scoped p sel in wait_cond p ~label:(Printf.sprintf "wait_visible %s" (q s)) (Cond.Visible s)
  let wait_hidden sel p = let s = scoped p sel in wait_cond p ~label:(Printf.sprintf "wait_hidden %s" (q s)) (Cond.Hidden s)
  let expect_visible = wait_visible
  let expect_hidden = wait_hidden
  let expect_present sel p = let s = scoped p sel in wait_cond p ~label:(Printf.sprintf "expect_present %s" (q s)) (Cond.Present s)
  let expect_detached sel p = let s = scoped p sel in wait_cond p ~label:(Printf.sprintf "expect_detached %s" (q s)) (Cond.Detached s)
  let expect_text sel t p = let s = scoped p sel in wait_cond p ~label:(Printf.sprintf "expect_text %s %s" (q s) (q (trunc 40 t))) (Cond.Text (s, t))
  let expect_value sel v p = let s = scoped p sel in wait_cond p ~label:(Printf.sprintf "expect_value %s %s" (q s) (q (trunc 40 v))) (Cond.Value (s, v))
  let expect_checked sel p = let s = scoped p sel in wait_cond p ~label:(Printf.sprintf "expect_checked %s" (q s)) (Cond.Checked (s, true))
  let expect_unchecked sel p = let s = scoped p sel in wait_cond p ~label:(Printf.sprintf "expect_unchecked %s" (q s)) (Cond.Checked (s, false))
  let expect_attr sel n v p = let s = scoped p sel in wait_cond p ~label:(Printf.sprintf "expect_attr %s [%s]=%s" (q s) n (q v)) (Cond.Attr (s, n, v))
  let expect_count sel n p = let s = scoped p sel in wait_cond p ~label:(Printf.sprintf "expect_count %s %d" (q s) n) (Cond.Count (s, n))
  let expect_url sub p = wait_cond p ~label:(Printf.sprintf "expect_url %s" (q sub)) (Cond.Url sub)
  let expect_js ?(descr = "expect_js") expr p = wait_cond p ~label:(Printf.sprintf "%s %s" descr (q (trunc 50 expr))) (Cond.Js expr)
  let wait_for ?(descr = "wait_for") expr p = wait_cond p ~label:(Printf.sprintf "%s %s" descr (q (trunc 50 expr))) (Cond.Js expr)

  (* ---- reads (terminal in a pipe) ---- *)
  let read_text sel p =
    let s = scoped p sel in
    ignore (wait_cond p ~label:(Printf.sprintf "read_text %s" (q s)) (Cond.Present s));
    Option.value ~default:"" (B.read_text p.backend ~selector:s)
  let read_count sel p = B.read_count p.backend ~selector:(scoped p sel)
  let read_value sel p = B.read_value p.backend ~selector:(scoped p sel)
  let read_attr sel name p = B.read_attr p.backend ~selector:(scoped p sel) ~name
  let read_url p = B.current_url p.backend

  (* ---- escape hatches (best-effort; for assertions on JS use expect_js) ---- *)
  let eval js p = ignore (B.eval p.backend js); p
  let eval_get js p = B.eval p.backend js

  (* ===================================================================== runner ==== *)
  type test = { name : string; file : string; body : page -> unit }

  let registry : test list ref = ref []
  let test name body = registry := { name; file = ""; body } :: !registry
  let test_loc ~name ~file body = registry := { name; file; body } :: !registry  (* ppx (let%browser) *)
  let registered () = List.rev !registry

  (* the runner's result/outcome/summary types live in {!Reporter} (they don't depend on the
     backend), re-exported here so callers keep using [D.result], [D.Failed_assert], etc. *)
  type outcome = Reporter.outcome = Passed | Failed_assert | Errored | Timed_out
  type result = Reporter.result = { name : string; outcome : outcome; ms : float; failure : Failure.t option }
  type report = Reporter.summary = { results : result list; passed : int; failed : int }

  type config = {
    jobs : int; retries : int; bail : bool; grep : string option;
    only_file : string option;  (* run only tests registered from this source file (basename match) *)
    base_url : string; endpoints : (string * string) list; step_timeout : float; test_timeout : float;
    screenshot_dir : string option;  (* Some dir → write <dir>/<test>.png on failure; None → off *)
  }
  let default_config =
    { jobs = 1; retries = 0; bail = false; grep = None; only_file = None; base_url = ""; endpoints = []; step_timeout = 5.0;
      test_timeout = 30.0; screenshot_dir = None }

  (* how to re-run just this test, copy-pasteable. Prefix from FENNEC_HUNT_RERUN (wrappers set
     it, e.g. "sh examples/site/test/browser/run.sh") else the executable name; the test name is
     single-quote-escaped so spaces/specials survive a shell. *)
  let shell_quote s = "'" ^ String.concat "'\\''" (String.split_on_char '\'' s) ^ "'"
  let rerun_for name =
    let prefix = match Sys.getenv_opt "FENNEC_HUNT_RERUN" with Some p when p <> "" -> p | _ -> Filename.basename Sys.executable_name in
    Printf.sprintf "%s --grep %s" prefix (shell_quote name)

  (* one attempt: returns (failure kind option, trace). [provision] only has to run the body
     with a fresh backend and clean up — the outcome is captured in a ref, so [provision]
     stays the natural [(backend -> unit) -> unit] rather than threading our result type. *)
  let run_once ~clock ~config ~provision t : Failure.kind option * Failure.step list * string option =
    let trace = ref [] and kind = ref None and shot = ref None in
    provision (fun backend ->
        let page =
          { backend; now = (fun () -> Eio.Time.now clock); base_url = config.base_url; endpoints = config.endpoints;
            scope = ""; who = ""; timeout = config.step_timeout; trace }
        in
        (try
           match Eio.Time.with_timeout clock config.test_timeout (fun () -> t.body page; Ok ()) with
           | Ok () -> ()
           | Error `Timeout -> kind := Some (Failure.Timed_out config.test_timeout)
         with
         | Step_failed -> kind := Some Failure.Assertion
         | e -> kind := Some (Failure.Errored (Printexc.to_string e)));
        (* capture the screenshot HERE — inside the provision callback, while the backend is
           still alive (the switch tears it down on return). Only on failure + when enabled. *)
        if !kind <> None && config.screenshot_dir <> None then shot := B.screenshot backend);
    (!kind, List.rev !trace, !shot)

  let outcome_of_kind = function
    | Failure.Assertion -> Failed_assert
    | Failure.Errored _ -> Errored
    | Failure.Timed_out _ -> Timed_out

  (* write a captured PNG to <dir>/<sanitized test name>.png; return the path (best-effort). *)
  let write_screenshot dir name png =
    try
      (try Unix.mkdir dir 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ());
      let safe = String.map (fun ch -> match ch with 'A'..'Z' | 'a'..'z' | '0'..'9' | '-' | '_' -> ch | _ -> '_') name in
      let path = Filename.concat dir (safe ^ ".png") in
      Out_channel.with_open_bin path (fun oc -> Out_channel.output_string oc png);
      Some path
    with _ -> None

  let run_test ?reporter ~clock ~config ~provision (t : test) : result =
    (match reporter with Some rep -> Reporter.test_started rep t.name | None -> ());
    let t0 = Eio.Time.now clock in
    let rec attempt n =
      match run_once ~clock ~config ~provision t with
      | None, _, _ -> (None, [], None)
      | (Some _ as k), trace, shot -> if n < config.retries then attempt (n + 1) else (k, trace, shot)
    in
    let kind, trace, shot = attempt 0 in
    let ms = (Eio.Time.now clock -. t0) *. 1000.0 in
    let outcome, failure =
      match kind with
      | None -> (Passed, None)
      | Some k ->
        let screenshot = match config.screenshot_dir, shot with
          | Some dir, Some png -> write_screenshot dir t.name png
          | _ -> None
        in
        (outcome_of_kind k, Some { Failure.test = t.name; trace; kind = k; rerun = rerun_for t.name; screenshot })
    in
    let r = { name = t.name; outcome; ms; failure } in
    (match reporter with Some rep -> Reporter.test_finished rep r | None -> ());
    r

  let select config tests =
    let by_file =
      match config.only_file with
      | None -> tests
      | Some f -> List.filter (fun (t : test) -> t.file <> "" && Cdp.contains t.file f) tests
    in
    match config.grep with None -> by_file | Some g -> List.filter (fun (t : test) -> Cdp.contains t.name g) by_file

  let run ?reporter ~clock ~config ~provision tests : report =
    let tests = select config tests in
    let results =
      if config.bail then begin
        let rec go = function
          | [] -> []
          | t :: rest ->
            let r = run_test ?reporter ~clock ~config ~provision t in
            if r.outcome = Passed then r :: go rest else [ r ]
        in
        go tests
      end
      else begin
        let arr = Array.of_list tests in
        let out = Array.make (Array.length arr) None in
        let sem = Eio.Semaphore.make (max 1 config.jobs) in
        Eio.Fiber.all
          (Array.to_list
             (Array.mapi
                (fun i t () ->
                  Eio.Semaphore.acquire sem;
                  Fun.protect ~finally:(fun () -> Eio.Semaphore.release sem)
                    (fun () -> out.(i) <- Some (run_test ?reporter ~clock ~config ~provision t)))
                arr));
        Array.to_list out |> List.filter_map Fun.id
      end
    in
    let passed = List.length (List.filter (fun r -> r.outcome = Passed) results) in
    { results; passed; failed = List.length results - passed }
end
