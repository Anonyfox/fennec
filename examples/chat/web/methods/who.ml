(* Server-only helpers for the methods. A plain .ml here is never mirrored into the browser bundle
   (the client mirror takes the .mlx method files only), so Accounts and the clock stay server-side. *)

(* the calling fox's handle — an anonymous caller is refused ("Sign in first") *)
let handle () : string =
  match Fennec_accounts.Accounts.(find_user (current ()) (By_id (Pulse.signed_in ()))) with
  | Ok (Some { username = Some name; _ }) -> name
  | _ -> Pulse.forbidden ~reason:"unknown account" ()

(* The latency-compensation demo: open the app with ?slow=1 in a DEV build and every send holds its
   server reply for [dev_delay_secs] — the optimistic howl sits there pending (dimmed) the whole time,
   then settles. A release build ignores the flag. [Fennec.sleep] suspends this method's fiber only,
   never the domain. *)
let dev_delay_secs = 1.5
let dev_delay slow = if slow && Fennec.is_dev then Fennec.sleep dev_delay_secs
