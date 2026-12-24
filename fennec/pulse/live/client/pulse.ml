(* The ambient client facade over the one page connection (Ddp_client.default ()). Lives above the
   virtual ddp_client boundary, so it's identical on the browser and SSR builds. *)
let connect ?path ?persist ?chrome () = ignore (Ddp_client.connect ?path ?persist ?chrome ())
let subscribe ~name () = Ddp_client.use_subscribe (Ddp_client.default ()) ~name ()

let subscribe_with p v =
  Ddp_client.use_subscribe (Ddp_client.default ()) ~name:(Publication.name p) ~params:(Publication.encode p v) ()
let call m a = Ddp_client.call_m (Ddp_client.default ()) m a
let status () = Ddp_client.status (Ddp_client.default ())
let pending_writes () = Ddp_client.pending_writes (Ddp_client.default ())
let refused () = Ddp_client.refused (Ddp_client.default ())

(* the per-model client view, branded (Meteor's collection object): module Tasks = Pulse.Collection (Task) *)
module Collection = Ddp_client.Collection

(* ---- the web/methods/ side of the SAME facade: declare a method + read its caller ----
   A web/methods/*.mlx lowers to [Pulse.method_] (the fur ppx derives the contract from the signature —
   you rarely write it by hand). Inside a handler, or its [let%authorize] guard, the caller is AMBIENT:
   [Pulse.user_id ()] is Meteor's [this.userId], [Pulse.forbidden ()] denies (the server turns it into a
   403). These re-export the internal [Rpc] seam so a method file — and every downstream dev — only ever
   names [Pulse]. *)
type invocation = Rpc.invocation

let method_ = Rpc.method_
let user_id = Rpc.user_id
let remote_ip = Rpc.remote_ip
let forbidden = Rpc.forbidden

exception Forbidden = Rpc.Forbidden
let signed_in () = match user_id () with Some u -> u | None -> raise (Forbidden "Sign in first")

(* per-(name, caller) token buckets: (tokens, last refill) — one table behind a mutex, since methods run
   on several worker domains *)
let buckets : (string, float * float) Hashtbl.t = Hashtbl.create 64
let buckets_lock = Mutex.create ()

let take ~now ~key ~burst ~per_second =
  let burst = float_of_int burst in
  Mutex.protect buckets_lock (fun () ->
      let tokens, last = Option.value (Hashtbl.find_opt buckets key) ~default:(burst, now) in
      let tokens = Float.min burst (tokens +. ((now -. last) *. per_second)) in
      if tokens >= 1. then (Hashtbl.replace buckets key (tokens -. 1., now); true)
      else (Hashtbl.replace buckets key (tokens, now); false))

let limit ~name ~burst ~per_second () =
  let caller = match (user_id (), remote_ip ()) with Some u, _ -> u | None, Some ip -> "ip:" ^ ip | None, None -> "" in
  if not (take ~now:(Fur.now ()) ~key:(name ^ "\000" ^ caller) ~burst ~per_second) then
    raise (Forbidden "Slow down — try again in a moment")
exception Missing = Rpc.Missing
exception Invalid = Rpc.Invalid
let invalid = Rpc.invalid
let not_found = Rpc.not_found

(* Meteor's [Random], over the engine's own id minting; [Stdlib.Random] stays reachable through it *)
module Random = struct
  include Stdlib.Random

  let id ?(n = 17) () = Query.Id.random_id ~n ()
end
