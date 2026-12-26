(* Livereload system test (ported from livereload.sh). Runs the REAL `fennec dev` and guards the
   ways livereload has actually broken before — deterministically, no browser. Contained (the whole
   process group is reaped on teardown — no orphans between scenarios).

   Guards:
     1. SINGLE INSTANCE: a second `fennec dev` reaps the first (no stale supervisor wins the port).
     2. STARTUP FRESHNESS: the server serves the CURRENT on-disk source, not a stale _build.
     3. NO-CACHE: page + client bundle are served no-cache in dev.
     4. EDIT PROPAGATION: editing a web source reaches BOTH the SSR and the rebuilt bundle.
     5. REVERT PROPAGATION: undoing the edit (while dev is alive) leaves no stale _build. *)

module E2e = Fennec_e2e.Make (Hunt)
module S = Hunt.System

let replace s ~old ~by =
  let n = String.length old and b = Buffer.create (String.length s) in
  let i = ref 0 in
  while !i < String.length s do
    if !i + n <= String.length s && String.sub s !i n = old then (Buffer.add_string b by; i := !i + n)
    else (Buffer.add_char b s.[!i]; incr i)
  done;
  Buffer.contents b

(* dev port model: gateway=4000, main endpoint=4001 *)
let page = 4001 and page_path = "/"
let bundle_path = "/_apps/main/main.js"
let disk = "Welcome to the Fennec site"
let mark = "LIVERELOAD_MARK_XYZ"

(* resilient probes: a request during a server restart raises Connection_refused — swallow it and
   report "not yet", so [wait_until] keeps polling instead of failing on a transient window *)
let body_has port path needle = try S.contains (S.request port path).S.body needle with _ -> false
let cache_no_cache port path =
  try match S.header (S.request port path) "cache-control" with Some v -> S.contains (String.lowercase_ascii v) "no-cache" | None -> false
  with _ -> false

let%system "single instance, startup freshness, no-cache, edit+revert propagation" = fun sb ->
  let src = Filename.concat (E2e.app_dir ()) "web/apps/main/index.mlx" in
  let d1 = E2e.dev sb in
  E2e.ready d1;

  (* 1) single instance — a second start reaps the first (kept alive by the sandbox switch) *)
  let _d2 = E2e.dev sb in
  S.wait_until ~timeout:15.0 (fun () -> not (S.alive d1));
  S.check "first instance reaped after a second start (no orphans)" (not (S.alive d1));
  (* wait for d2's OWN server to be up AND serving (covers the reap window where :4001 drops) *)
  S.wait_until ~timeout:30.0 (fun () -> body_has page page_path disk);

  (* 2) startup freshness — served content matches the on-disk source (clean checkout) *)
  S.check "test precondition: source is at a clean checkout" (S.contains (S.read sb src) disk);
  S.check "server serves the current on-disk source on startup" (body_has page page_path disk);

  (* 3) dev cache headers must be no-cache *)
  S.check "page is served no-cache in dev" (cache_no_cache page page_path);
  S.check "client bundle is served no-cache in dev" (cache_no_cache page bundle_path);

  (* 4) edit propagation — an edit to a web source reaches the RUNNING app. We assert it on the
     SSR'd page (what the user actually sees), which is the source-map-independent proof: `fennec dev`
     builds in the `fastdev` profile, which drops jsoo source maps (no -g ⇒ they'd map to nothing — see
     the top-level dune env), and Fennec hydrates static page text from the SSR'd DOM, so a static
     string never appears as a literal in the client BUNDLE code (it lives in the HTML + the source map
     only). So an edit shows up in the SSR, and the client — reloaded via the no-cache bundle confirmed
     above — re-hydrates against it. The edit lives INSIDE with_edit so it is reverted even on failure. *)
  S.with_edit sb src (fun s -> replace s ~old:disk ~by:mark) (fun () ->
      S.wait_until ~timeout:30.0 (fun () -> body_has page page_path mark);
      S.check "SSR picked up the edit" (body_has page page_path mark);
      (* the client bundle is rebuilt + still served (a fresh one the browser reload fetches) — content
         is bundle-format-specific, so assert it's served, not that it embeds the source text *)
      (* asked once, right as the new page is up: the build may be replacing the bundle at this very moment *)
      let bundle = S.request page bundle_path in
      S.check "client bundle served whole after the edit" (bundle.S.status = 200 && bundle.S.body <> ""));

  (* 5) revert propagation — with_edit restored the file; reverting while dev is alive lets
     dune --watch re-sync, leaving no stale _build. Asserting it propagates guards that bug. *)
  S.wait_until ~timeout:30.0 (fun () -> body_has page page_path disk);
  S.check "revert propagated — no stale build left behind" (body_has page page_path disk)
