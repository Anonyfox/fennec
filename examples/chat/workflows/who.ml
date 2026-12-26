module Accounts = Fennec.Accounts

(* the handle of the fox who asks *)
let handle me : string =
  match Accounts.find_user (Accounts.current ()) (Accounts.By_id me) with
  | Ok (Some { username = Some name; _ }) -> name
  | _ -> Pulse.forbidden ~reason:"unknown account" ()

(* The latency-compensation demo: open the app with ?slow=1 in a DEV build and every send holds its
   server reply for [dev_delay_secs] — the optimistic howl sits there pending (dimmed) the whole time,
   then settles. A release build ignores the flag. [Fennec.sleep] suspends this method's fiber only,
   never the domain. *)
let dev_delay_secs = 1.5
let dev_delay slow = if slow && Fennec.is_dev then Fennec.sleep dev_delay_secs
