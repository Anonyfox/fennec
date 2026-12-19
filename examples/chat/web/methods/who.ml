(* Server-only helpers for the methods. A plain .ml here is never mirrored into the browser bundle
   (the client mirror takes the .mlx method files only), so Accounts and the clock stay server-side. *)

(* the calling fox's handle — or a clean "sign in" denial for an anonymous caller *)
let handle () : string =
  match Pulse.user_id () with
  | None -> Pulse.forbidden ~reason:"sign in" ()
  | Some uid -> (
    match Fennec_accounts.Accounts.(find_user (current ()) (By_id uid)) with
    | Ok (Some { username = Some name; _ }) -> name
    | _ -> Pulse.forbidden ~reason:"unknown account" ())

(* The latency-compensation demo: open the app with ?slow=1 in a DEV build and every send holds its
   server reply for [dev_delay_secs] — the optimistic howl sits there pending (dimmed) the whole time,
   then settles. A release build ignores the flag. [sleep] is the server's clock-backed sleep, captured
   at boot (Fennec.serve ~on_start): it suspends this method's fiber only, never the domain. *)
let sleep : (float -> unit) ref = ref (fun _ -> ())
let dev_delay_secs = 1.5
let dev_delay slow = if slow && Paw.Dev_proto.is_dev () then !sleep dev_delay_secs

(* send_message's per-fox throttle: a token bucket of 10 messages, refilling over 10 s — a burst is
   fine, a flood is refused (the accounts login throttle, keyed on the account instead of the IP).
   One process-wide table behind a mutex: methods run on several worker domains. *)
let buckets : (string, float * float) Hashtbl.t = Hashtbl.create 64
let lock = Mutex.create ()
let burst = 10. and per_sec = 1.

let throttle_send () =
  let user = Option.value (Pulse.user_id ()) ~default:"" in
  let now = Unix.gettimeofday () in
  let ok =
    Mutex.protect lock (fun () ->
        let tokens, last = Option.value (Hashtbl.find_opt buckets user) ~default:(burst, now) in
        let tokens = Float.min burst (tokens +. ((now -. last) *. per_sec)) in
        if tokens >= 1. then (Hashtbl.replace buckets user (tokens -. 1., now); true)
        else (Hashtbl.replace buckets user (tokens, now); false))
  in
  if not ok then Pulse.forbidden ~reason:"slow down — too many messages" ()
