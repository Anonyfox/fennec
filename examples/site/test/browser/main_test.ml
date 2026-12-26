(* The site's browser suite for `fennec test browser` — the main app's end-to-end behaviours
   driven through a real headless Chrome over CDP (zero npm, no chromedriver). No base_url: the
   harness boots a DEDICATED isolated instance per suite and hands it via HUNT_URL; a
   leading-'/' path resolves against it. Each [test] runs in its own fresh isolated context (own
   cookies/localStorage), so they're independent and the runner can fan them out in parallel. *)
open Hunt.Browser
module E2e = Fennec_e2e.Make (Hunt)


let%browser "hydration + isomorphic data (fast-render seed)" = fun page ->
  page
  |> goto "/" |> E2e.hydrated
  |> expect_text ".greeting .msg" "Hello from the server"
  |> expect_text ".greeting .gstatus" "(ready)" (* seeded → ready immediately, no flash *)
  |> expect_text ".bdata" "fetched live in the browser" (* client-only data, fetched post-hydration *)
  |> expect_text ".mounted" "mounted"
  |> ignore

let%browser "browser capabilities: an image loaded before hydration, geometry, clipboard, a timer" = fun page ->
  page
  |> goto "/" |> E2e.hydrated
  |> expect_text ".kit-loaded" "image loaded" (* the inline SVG settled before hydration: onLoad still ran *)
  |> expect_text ".kit-measured" "measured"
  |> click ".kit-copy"
  |> expect_text ".kit-copied" "cop" (* "copied", or "copy refused" where headless denies the clipboard *)
  |> expect_text ".kit-after" "timer fired"
  |> ignore

let%browser "local signal state (counter increments/decrements)" = fun page ->
  page
  |> goto "/" |> E2e.hydrated
  |> click ".cbtn.inc" |> expect_text ".count" "1"
  |> click ".cbtn.inc" |> expect_text ".count" "2"
  |> click ".cbtn.dec" |> expect_text ".count" "1"
  |> ignore

let%browser "localStorage persists across reloads (Browser facade)" = fun page ->
  page
  |> goto "/" |> E2e.hydrated
  |> expect_text ".visits" "visits (localStorage): 1"
  |> goto "/" |> E2e.hydrated
  |> expect_text ".visits" "visits (localStorage): 2"
  |> ignore

let%browser "data refetch hits the network and resolves" = fun page ->
  page
  |> goto "/" |> E2e.hydrated
  |> click "#refetch"
  |> expect_js ~descr:"the page was asked for it again" "performance.getEntriesByType('resource').filter(e => e.name.includes('fur-data=')).length === 1"
  |> expect_text ".greeting .gstatus" "(ready)"
  |> expect_text ".greeting .msg" "Hello from the server"
  |> ignore

let%browser "SPA navigation (client-side, no full reload)" = fun page ->
  page
  |> goto "/" |> E2e.hydrated
  |> eval "window.__spa = 1"
  |> click ".nav-link[href=\"/products\"]"
  |> expect_url "/products"
  |> expect_text ".stats" "todos in store"
  |> expect_js ~descr:"window marker survived (no full reload happened)" "window.__spa===1"
  |> ignore

let%browser "global store + controlled form + keyed list" = fun page ->
  page
  |> goto "/products" |> E2e.hydrated
  |> expect_text ".stats" "todos in store: 0"
  |> type_enter "#todo-input" "milk"
  |> expect_text ".stats" "todos in store: 1"
  |> expect_text ".todo-items" "milk"
  |> fill "#todo-input" "eggs" |> click "#add"
  |> expect_text ".stats" "todos in store: 2"
  |> click ".todo .rm"
  |> expect_text ".stats" "todos in store: 1"
  |> ignore

let%browser "dynamic route param via typed path link" = fun page ->
  page
  |> goto "/products" |> E2e.hydrated
  |> click ".p7"
  |> expect_url "/products/7"
  |> expect_text "h1" "Product #7"
  |> ignore

let%browser "a layout within the layout stays from chapter to chapter, with what was typed" = fun page ->
  page
  |> goto "/guide/start" |> E2e.hydrated
  |> fill "#chapter-filter" "route"
  |> expect_texts ".chapter" [ "File routes"; "Catalog routes" ]
  |> click ".chapter:has-text(\"Catalog\")"
  |> expect_url "/guide/routing/catalogs"
  |> expect_text "h1" "Catalog routes"
  |> expect_text ".chapter.here" "Catalog routes"
  |> expect_value "#chapter-filter" "route"
  |> ignore

let%browser "catch-all renders not_found with the unmatched path" = fun page ->
  page
  |> goto "/nope/xyz" |> E2e.hydrated
  |> expect_text ".missing" "no route: /nope/xyz"
  |> ignore

let%browser "per-app bundle isolation: main bundle excludes admin code" = fun page ->
  page
  |> goto "/" |> E2e.hydrated
  |> expect_js ~descr:"main bundle does not contain 'admin actions'"
       "(async()=>!(await (await fetch('/_apps/main/main.js')).text()).includes('admin actions'))()"
  |> ignore

(* forced-race stress: navigation + execution-context swaps. With loaderId-matched loads and
   context-pinned evals these must be deterministic, every run. *)
let%browser "STRESS: 6 rapid reloads keep localStorage + hydration consistent" = fun page ->
  let p = page |> goto "/" |> E2e.hydrated |> expect_text ".visits" "visits (localStorage): 1" in
  let final =
    List.fold_left
      (fun p n -> p |> goto "/" |> E2e.hydrated |> expect_text ".visits" (Printf.sprintf "visits (localStorage): %d" n))
      p [ 2; 3; 4; 5; 6 ]
  in
  ignore final

let%browser "STRESS: assert immediately after navigation (no settle), many pages" = fun page ->
  page
  |> goto "/products" |> expect_text "h1" "Products"
  |> goto "/about" |> expect_text "h1" "About"
  |> goto "/" |> expect_text "h1" "Welcome to the Fennec site"
  |> goto "/products/7" |> expect_text "h1" "Product #7"
  |> goto "/nope/zzz" |> expect_text ".missing" "no route: /nope/zzz"
  |> goto "/" |> expect_text "h1" "Welcome to the Fennec site"
  |> ignore

(* streaming responses (server send_chunked / send_file) proven over a real fetch *)
let%browser "send_chunked streams + the client reassembles the chunks" = fun page ->
  page
  |> goto "/" |> E2e.hydrated
  |> eval "fetch('/api/stream').then(r => r.text()).then(t => { window.__stream = t })"
  |> wait_for ~descr:"chunked body reassembled" "window.__stream === 'chunk-1chunk-2chunk-3'"
  |> ignore

let%browser "send_file streams a file body with the right bytes" = fun page ->
  page
  |> goto "/" |> E2e.hydrated
  |> eval "fetch('/api/download').then(r => r.text()).then(t => { window.__dl = t })"
  |> wait_for ~descr:"downloaded file body" "window.__dl === 'hello from send_file'"
  |> ignore

(* THE FULL REALTIME LOOP, in a real browser: the page connects a DDP WebSocket, subscribes
   to "tasks", and renders the live merge store. First we see the seeded docs (server→client initial
   data over the socket); then clicking "Add task" calls the addTask method — the server inserts and
   the new doc is pushed back through the open subscription (server→client live push) and rendered
   reactively. burrow → reactive → DDP → realtime server → jsoo client → Fur signal → DOM. *)
let%browser "realtime DDP: subscribe renders seeded tasks; addTask pushes live" = fun page ->
  page
  |> goto "/" |> E2e.hydrated
  |> expect_text ".tasks .task-items" "Buy milk"
  |> expect_text ".tasks .task-items" "Walk the dog"
  |> click ".tasks .add-task"
  |> expect_text ".tasks .task-items" "Task 1"
  |> ignore

(* the JS escape hatch: the dropped scripts/main.ts (TS) was bundled by esbuild into /_apps/main/vendor.js
   and loaded in <head> BEFORE the jsoo app bundle — so its side effect ran (data-vendor) and the window
   global it defines is reachable (as OCaml would reach it via js_of_ocaml FFI: ...##.fennecVendor). *)
let%browser "JS escape hatch: scripts/ vendor bundle runs before hydration; its globals are FFI-ready" = fun page ->
  page
  |> goto "/" |> E2e.hydrated
  |> wait_for ~descr:"vendor side effect ran" "document.documentElement.dataset.vendor === 'ready'"
  |> wait_for ~descr:"vendor global callable"
       "window.fennecVendor && window.fennecVendor.greet('Ada') === 'vendor says hi to Ada'"
  |> ignore
