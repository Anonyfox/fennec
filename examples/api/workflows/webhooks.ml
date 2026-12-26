(* Telling others what happened. Each delivery is signed with the secret of its hook, and comes again until the other side has taken it, for
   three days. So it can come twice, and has an id by which that is seen. *)

module Pulse = Fennec.Pulse

module Delivery = struct
  type t = { url : string; secret : string; body : string; at : string } [@@deriving model]
end

let deliver ~id { Delivery.url; secret; body; at } =
  let headers =
    [ ("content-type", "application/json"); ("x-trails-signature", Paw.Webhook.sign ~secret body); ("x-trails-delivery", id); ("x-trails-timestamp", at) ]
  in
  (* anybody can write any address, so it must not lead to what only this server can reach. A developer's own listener is on this machine *)
  let answer = Paw.Client.request ~net:(Fennec.net ()) ~public:(not Fennec.is_dev) ~meth:"POST" ~headers ~body url in
  if answer.status < 200 || answer.status >= 300 then failwith (Printf.sprintf "%s answered %d" url answer.status)

(* one that is slow holds up none of the others *)
let deliveries = Pulse.Outbox.define ~at_once:8 "webhook" Delivery.codec deliver

module Clicked = struct
  type t = { event : string; slug : string; url : string; clicks : int; referrer : string; at : string } [@@deriving model]
end

module Tested = struct
  type t = { event : string; message : string; at : string } [@@deriving model]
end

let send (hook : Hook.t) ~at body = Pulse.Outbox.send deliveries { Delivery.url = hook.url; secret = hook.secret; body; at }

let click hook ~(trail : Trail.t) ~referrer ~at =
  send hook ~at (Sift.encode_json Clicked.codec { event = "click"; slug = trail.slug; url = trail.url; clicks = trail.clicks; referrer; at })

let test hook =
  let at = Stamp.now () in
  send hook ~at (Sift.encode_json Tested.codec { event = "test"; message = "hello from trails"; at })

let of_key key_id = Hook.(where [%q key_id = key_id])

let register ~key_id ~url ~every_n =
  Hook.create { id = ""; key_id; url; secret = "whs_" ^ Pulse.Random.secret ~n:40 (); every_n; created_at = Stamp.now () }
