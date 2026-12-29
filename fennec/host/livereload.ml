(* Livereload server glue (dev only). A pure RELAY: it holds the set of connected
   livereload browsers and broadcasts a frame to them on demand. It watches
   nothing — all filesystem watching lives in the CLI (the one process that links
   the native fs-event watcher). On a served-asset change the CLI pings the dev
   control socket and the framework relays the frame here via [broadcast]:

     - "css"    -> stylesheet hot-swap (no reload)
     - anything -> full reload

   Backend reloads need no frame at all: when the CLI restarts the server the
   socket simply drops, and the client script reloads on reconnect. So this module
   exists only to (a) hold the browser sockets ([register]) and (b) deliver the
   CLI's client-edit signal to them ([broadcast]).

   The CLI starts a server as soon as it is compiled, while the scripts of the pages are still being
   made. Such a server is created [~held]: it registers reconnecting browsers but greets none of them
   until [release] — the greeting is what makes a browser reload, so it must not reload onto a script
   still being written. With [patch] a page that shows the state before this one takes over the modules
   that have changed instead (see Livereload_page): it is told so before it is greeted.

   Wire it by pointing the [Livereload_page.endpoint] websocket at [register]; the
   dev control listener (see Fennec.serve) calls [broadcast]. *)

open Paw

type t = {
  clients : (int, string -> unit) Hashtbl.t;
  mutable next : int;
  mutable held : bool;
  mutable patch : string option; (* what a page that shows the state before this one has to do *)
}

let create ?(held = false) () = { clients = Hashtbl.create 16; next = 0; held; patch = None }

(* the server's boot id: a per-process nonce, stable for this process's life and DIFFERENT after
   a restart, so the client can tell "reconnected to the same server" (a blip — don't reload)
   from "the server was replaced" (a real backend rebuild — reload once). pid ALONE is not enough
   — the OS recycles pids, so a restart could land on the same number and the client would miss
   the reload. We pair it with the start time AND a random nonce (from a local PRNG, so the global
   Random state is untouched), so two boots can't collide even on a recycled pid within the same
   millisecond. *)
let new_id () =
  let nonce = Random.State.bits (Random.State.make_self_init ()) in
  Printf.sprintf "%d-%d-%d" (Unix.getpid ()) (int_of_float (Unix.gettimeofday () *. 1000.)) nonce

(* one for all cores, whichever asks first *)
let boot_id = Atomic.make None

let rec own_id () =
  match Atomic.get boot_id with Some id -> id | None -> ignore (Atomic.compare_and_set boot_id None (Some (new_id ()))); own_id ()

(* asked when it is needed: [fennec dev] loads this once, and forks it for each server *)
let state () = match Sys.getenv_opt Dev_proto.env_dev_state with Some state when state <> "" -> state | _ -> own_id ()

(* What a page gets while the server is held can have the script from before. So it is one of no state that is ever greeted, and loads again. *)
let state_of_page t = if t.held then state () ^ "-early" else state ()
let greeting () = "boot:" ^ state ()

let greet t send = try Option.iter send t.patch; send (greeting ()) with _ -> ()

(* register a browser's livereload socket; returns an unregister thunk. We greet the client
   with our boot id so it only reloads on a genuine restart, not on every reconnect. *)
let register t (send : string -> unit) : unit -> unit =
  t.next <- t.next + 1;
  let id = t.next in
  Hashtbl.replace t.clients id send;
  if not t.held then greet t send;
  fun () -> Hashtbl.remove t.clients id

let%test "an unheld server greets each browser as it registers" =
  let seen = ref [] in
  let t = create () in
  let (_ : unit -> unit) = register t (fun f -> seen := f :: !seen) in
  !seen = [ greeting () ]

let release ?patch t =
  if t.held then begin
    t.held <- false;
    t.patch <- patch;
    Hashtbl.iter (fun _ send -> greet t send) t.clients
  end

let%test "a held server greets no browser until release; then all of them, and later ones at once" =
  let got = Hashtbl.create 4 in
  let client name = fun frame -> Hashtbl.replace got name frame in
  let t = create ~held:true () in
  let (_ : unit -> unit) = register t (client "a") in
  let unregister_b = register t (client "b") in
  unregister_b ();
  let silent_while_held = Hashtbl.length got = 0 in
  release t;
  let greeted_a = Hashtbl.find_opt got "a" = Some (greeting ()) && not (Hashtbl.mem got "b") in
  let (_ : unit -> unit) = register t (client "c") in
  release t (* idempotent: no second greeting round *);
  silent_while_held && greeted_a && Hashtbl.find_opt got "c" = Some (greeting ())

let%test "what a page can take over it is told before the greeting, also one that comes later" =
  let heard = ref [] in
  let t = create ~held:true () in
  let client name = ignore (register t (fun frame -> heard := (name, frame) :: !heard) : unit -> unit) in
  client "a";
  release t ~patch:"patch {}";
  client "b";
  List.rev !heard = [ ("a", "patch {}"); ("a", greeting ()); ("b", "patch {}"); ("b", greeting ()) ]

let broadcast t (msg : string) =
  Hashtbl.iter (fun _ send -> try send msg with _ -> ()) t.clients

let count t = Hashtbl.length t.clients

(* The dev livereload paw. Mounted FIRST in every endpoint's pipeline (see
   Fennec.serve), it does two jobs with one paw — both built on existing
   primitives, no special server hook:
     - the livereload socket itself: a ws upgrade on [Livereload_page.endpoint] registers the
       browser's channel (so the dev control listener can push "reload"/"css"
       frames) and unregisters on close;
     - every other request: registers a before_send that injects the tiny client
       script into HTML responses in memory (never on disk), so the browser opens
       that socket. It passes the conn through (the app still answers).
   Because it runs before the answering paws, the injection hook is registered even
   though the app short-circuits the pipeline. It is a [~last] hook: it sees the page as finally
   written, so a branded error page ([Status_pages], registered later) gets the script too. *)
let is_html_response (r : Http.response) : bool =
  match Headers.get r.Http.headers "content-type" with
  (* tolerate casing/whitespace in the value: "Text/HTML", " text/html; charset=utf-8", … all
     count — otherwise such a page would silently get no script AND no no-cache override *)
  | Some ct ->
    let ct = String.lowercase_ascii (String.trim ct) in
    String.length ct >= 9 && String.sub ct 0 9 = "text/html"
  | None -> false

let paw (t : t) : Paw.t =
 fun c ->
  if Conn.path c = Livereload_page.endpoint then
    Conn.upgrade c (fun (ch : Ws_channel.t) ->
        let unregister = register t ch.Ws_channel.send in
        ch.Ws_channel.on_close <- unregister)
  else
    Conn.before_send ~last:true c (fun r ->
        if is_html_response r then
          (* inject the client script AND force the dev page to revalidate (no-cache): a reload
             after a restart must fetch the fresh SSR, not a heuristically-cached old page. The
             strong ETag downstream keeps this cheap (304 when unchanged). *)
          let headers =
            ("cache-control", "no-cache")
            :: List.filter
                 (fun (k, _) -> String.lowercase_ascii k <> "cache-control")
                 r.Http.headers
          in
          { r with Http.body = Livereload_page.inject_html ~state:(state_of_page t) r.Http.body; headers }
        else r)

let%test "a page that came before the scripts were ready is not taken for one of the new state" =
  let t = create ~held:true () in
  let page () =
    let c = Conn.respond (paw t (Conn.make (Http.make_request ~meth:Http.GET ~path:"/" ()))) { Http.status = 200; headers = [ ("content-type", "text/html") ]; body = "<body></body>" } in
    (Conn.apply_before_send c (Option.get (Conn.resp c))).Http.body
  in
  let is_of_state body = Hunt_unit.contains body (Livereload_page.script_tag ~state:(state ())) in
  let early = is_of_state (page ()) in
  release t;
  (not early) && is_of_state (page ())

let%test "a branded error page (Status_pages, registered after) still gets the livereload script" =
  let c = Conn.make (Http.make_request ~meth:Http.GET ~path:"/admin" ()) |> paw (create ()) in
  let c = Status_pages.make ~content_type:"text/html; charset=utf-8" ~render:(fun _ -> Some "<html><body>Sign in</body></html>") () c in
  let c = Conn.respond c { Http.status = 401; headers = []; body = "" } in
  let r = Conn.apply_before_send c (Option.get (Conn.resp c)) in
  Hunt_unit.contains r.Http.body "Sign in" && Hunt_unit.contains r.Http.body (Livereload_page.script_tag ~state:(state ()))
