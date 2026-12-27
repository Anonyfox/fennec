(* THE crown test of the realtime archetype: two foxes, two fully isolated browsers (own cookies, storage
   and socket — [another]), one live pipeline between them. A howl sent in one shows up in the other with no
   reload, both ways; "is typing…" crosses over and clears; a den that moved while you were elsewhere grows
   an unread badge, which reading it clears. Each certifies the whole loop: method → collection write →
   publication → merge box → client store → Fur signal → DOM.

   Every suite file boots its own app on a fresh database, so the accounts below are created here (local,
   throwaway test values). Each test uses its own pair of handles: the tests of one file share an instance. *)
open Hunt.Browser
module E2e = Fennec_e2e.Make (Hunt)

let password = "dune-den-test-7"

(* create an account through the join form; signed in, the open den (#oasis) and its composer appear *)
let join ?(path = "/") handle page =
  page
  |> goto path
  |> E2e.hydrated
  |> fill ".join input[placeholder=handle]" handle
  |> fill ".join input[type=password]" password
  |> click ".join button.secondary"
  |> expect_text ".rooms .me" handle
  |> wait_visible ".composer input"

let%browser "a howl from one fox appears for the other — live, both ways" = fun fennec ->
  let vulpes = another ~name:"vulpes" fennec in
  let fennec = join "fennec" fennec and vulpes = join "vulpes" vulpes in
  (* both are here: each sees two foxes in the den's presence row *)
  fennec |> expect_count ".here > span" 2 |> ignore;
  vulpes |> expect_count ".here > span" 2 |> ignore;
  (* fennec howls; it lands in fennec's own feed AND, pushed over the socket, in vulpes' *)
  fennec |> type_enter ".composer input" "yip from the dunes" |> expect_text ".feed" "yip from the dunes" |> ignore;
  vulpes |> expect_text ".feed .msg .body" "yip from the dunes" |> expect_text ".feed .msg .who" "fennec" |> ignore;
  (* and back *)
  vulpes |> type_enter ".composer input" "howl back" |> ignore;
  fennec |> expect_text ".feed" "howl back" |> expect_count ".feed .msg" 2 |> ignore

let%browser "is typing… crosses over, and clears on send" = fun fen ->
  let vul = another ~name:"vul" fen in
  let fen = join "fen" fen and vul = join "vul" vul in
  (* a keystroke is a throttled heartbeat with typing:true — the other fox sees it *)
  fen |> fill ".composer input" "hmm, let me th" |> ignore;
  vul |> expect_text ".typing" "fen is typing…" |> ignore;
  (* sending ends it at once (the send beats typing:false) *)
  fen |> press ".composer input" "Enter" |> ignore;
  vul
  |> expect_text ".feed" "hmm, let me th"
  |> expect_text_is ".typing" ""
  |> ignore

(* a link to ?lang=de keeps it, and the page that is live by then speaks it too *)
let%browser "two foxes in one den, each in their own language" = fun rosa ->
  let hans = another ~name:"hans" rosa in
  (* what Fennec says of a login, it says in German too *)
  let hans = hans |> goto "/?lang=de" |> E2e.hydrated |> fill ".join input[placeholder=Name]" "nobody" |> fill ".join input[type=password]" "wrong-guess" |> click ".join .primary" |> wait_visible ".join .error" |> expect_text ".join .error" "Das Passwort stimmt nicht" in
  let hans = hans |> goto "/?lang=de" |> E2e.hydrated |> expect_text ".join .primary" "Anmelden" in
  let hans =
    hans |> fill ".join input[placeholder=Name]" "hans" |> fill ".join input[type=password]" password |> click ".join button.secondary"
    |> expect_text ".rooms h2" "Baue" |> wait_visible ".composer input[placeholder='In #oasis heulen']"
  in
  let rosa = join "rosa" rosa in
  rosa |> fill ".composer input" "do you" |> ignore;
  hans |> expect_text ".typing" "rosa schreibt …" |> fill ".composer input" "ja" |> ignore;
  rosa |> expect_text ".typing" "hans is typing…" |> ignore;
  hans |> goto "/" |> E2e.hydrated |> expect_text ".rooms h2" "Baue" |> ignore

let%browser "…and expires on its own when the typist goes quiet" = fun ruby ->
  let sand = another ~name:"sand" ruby in
  let ruby = join "ruby" ruby and sand = join "sand" sand in
  ruby |> fill ".composer input" "half a thou" |> ignore;
  (* typing_until is 4 s out and the view's clock ticks each second: give this one wait a wider budget *)
  sand |> wait_up_to 9.
  |> expect_text ".typing" "ruby is typing…"
  |> expect_text_is ".typing" ""
  |> ignore

let%browser "a den that moves while you're elsewhere gets an unread badge; reading it clears it" = fun fox ->
  let kit = another ~name:"kit" fox in
  let fox = join "fox" fox and kit = join "kit" kit in
  (* kit wanders off to #night-howls *)
  kit |> click "button[data-room=night-howls]" |> wait_visible "button[data-room=night-howls].on" |> ignore;
  (* fox howls in #oasis — kit's room list marks it *)
  fox |> type_enter ".composer input" "anyone up?" |> expect_text ".feed" "anyone up?" |> ignore;
  kit
  |> wait_visible "button[data-room=oasis] .badge"
  (* going back reads it: the badge goes, and the howl is there *)
  |> click "button[data-room=oasis]"
  |> expect_text ".feed" "anyone up?"
  |> wait_hidden "button[data-room=oasis] .badge"
  |> ignore;
  (* fox, who sent it, never had a badge for its own howl *)
  fox |> expect_count "button[data-room=oasis] .badge" 0 |> ignore

let%browser "scrolled up, a new howl shows a chip instead of moving you; the chip takes you down" = fun dune ->
  let reed = another ~name:"reed" dune in
  let dune = join "dune" dune and reed = join "reed" reed in
  for i = 1 to 8 do ignore (dune |> type_enter ".composer input" (Printf.sprintf "howl %d" i)) done;
  (* reed's feed holds them all; squeeze it so it scrolls, and read back up into the history *)
  reed
  |> expect_text ".feed" "howl 8"   (* (#oasis also holds the earlier tests' howls: one instance per file) *)
  |> eval "const f = document.querySelector('.feed'); f.style.flex = 'none'; f.style.height = '120px'; f.scrollTop = -10000"
  |> wait_for ~descr:"scrolled up" "document.querySelector('.feed').scrollTop < -100"
  |> ignore;
  dune |> type_enter ".composer input" "psst, down here" |> ignore;
  reed
  |> expect_text ".feed-wrap .jump" "1 new message ↓"
  |> wait_for ~descr:"still reading history" "document.querySelector('.feed').scrollTop < -100"
  |> click ".feed-wrap .jump"
  |> wait_hidden ".feed-wrap .jump"
  |> wait_for ~descr:"back at the newest" "document.querySelector('.feed').scrollTop > -5"
  |> expect_text ".feed" "psst, down here"
  |> ignore

(* latency compensation, visible: with ?slow=1 (dev builds only) the server holds each send's reply, so
   the optimistic howl must already be on screen — pending — and then settle to the stamped author *)
let%browser "?slow=1 shows the optimistic howl pending, then it settles" = fun page ->
  join ~path:"/?slow=1" "pip" page
  |> type_enter ".composer input" "patience, kits"
  |> expect_text ".feed .msg.pending .body" "patience, kits"
  |> wait_hidden ".feed .msg.pending"
  |> expect_text ".feed .msg .who" "pip"
  |> ignore

(* the PWA: the server declares one, so the page's socket persists itself (no client code) — every
   subscription snapshots to local storage, and a reload comes back signed in with the den and its howls *)
let%browser "installable and warm: subscriptions persist locally, a reload comes straight back" = fun page ->
  join "ember" page
  |> type_enter ".composer input" "still here after a reload?"
  |> expect_text ".feed" "still here after a reload?"
  |> wait_for ~descr:"snapshots persisted" "Object.keys(localStorage).some(k => k.includes('sub:'))"
  |> goto "/"
  |> expect_text ".rooms .me" "ember"
  |> expect_text ".feed" "still here after a reload?"
  |> ignore

let%browser "the worker is installed and keeps what the app is made of" = fun page ->
  page
  |> goto "/"
  |> eval
       "navigator.serviceWorker.ready.then(async (worker) => { const all = await caches.keys(); const kept = await (await caches.open(all[0])).keys(); window.kept = all.length + ' ' + kept.map((one) => new URL(one.url).pathname).join(' '); })"
  |> wait_for ~descr:"one version, with the script, the sheet and both icons" "window.kept === '1 /_apps/den/de.js /_apps/den/main.css /_apps/den/main.js /icon-192.png /icon-512.png'"
  |> ignore
