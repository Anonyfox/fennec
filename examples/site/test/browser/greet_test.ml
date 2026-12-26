(* A page with a load, in a browser: it is there before any script, its own script takes it over, and it has live data too. *)
open Hunt.Browser
module E2e = Fennec_e2e.Make (Hunt)


let%browser "/greet: what the server computed is there at once, and then it lives" =
 fun page ->
  page
  |> goto "/greet?name=Ada"
  |> expect_text "#greet h1" "Hello, Ada!"
  |> expect_text "#greet .seed" "server-computed start = 3"
  |> E2e.hydrated
  |> expect_text "#greet .count" "3" (* the live counter STARTS at the seeded count *)
  |> click ".cbtn.inc"
  |> expect_text "#greet .count" "4"
  |> ignore

let%browser "the same page at /hi/:name" = fun page ->
  page
  |> goto "/hi/World"
  |> expect_text "#greet h1" "Hello, World!"
  |> E2e.hydrated
  |> expect_text "#greet .count" "5" (* String.length "World" = 5, seeded into the live counter *)
  |> ignore

let%browser "live data in it, over the socket" =
 fun page ->
  page
  |> goto "/greet?name=Ada"
  |> E2e.hydrated
  |> expect_text ".tasks .task-items" "Buy milk"
  |> click ".tasks .add-task"
  |> expect_text ".tasks .task-items" "Task 1"
  |> ignore

let%browser "a component in it that fetches for itself has its data at once, and asks this page for it again" =
 fun page ->
  page
  |> goto "/greet?name=Ada"
  |> expect_text ".greeting .msg" "Hello from the server"
  |> E2e.hydrated
  |> expect_text ".greeting .gstatus" "(ready)"
  |> click "#refetch"
  |> expect_js ~descr:"the page was asked for it again" "performance.getEntriesByType('resource').filter(e => e.name.includes('fur-data=')).length === 1"
  |> expect_text ".greeting .gstatus" "(ready)"
  |> expect_text ".greeting .msg" "Hello from the server"
  |> ignore

let%browser "handler: a button's action runs on the server, and what it refuses stays on the page after hydration" =
 fun page ->
  page
  |> goto "/greet?name=Ada"
  |> E2e.hydrated
  |> fill ".rename input[name=who]" "Grace"
  |> click ".rename button"
  |> expect_text "#greet h1" "Hello, Grace!"
  |> E2e.hydrated
  |> fill ".rename input[name=who]" "fennec"
  |> click ".rename button"
  |> expect_text "#greet [role=alert]" "One desert fox is enough"
  |> E2e.hydrated
  |> expect_text "#greet [role=alert]" "One desert fox is enough"
  |> expect_text "#greet h1" "Hello, Grace!"
  |> ignore
