(* A webhook registration — where (and how often) a key's click events get delivered. The SECRET is
   the HMAC key consumers verify deliveries with: minted server-side (never caller-chosen), shown in
   full exactly once at registration, and stored in CLEARTEXT — unavoidable and normal for webhook
   systems (HMAC is symmetric: signing each delivery needs the very secret), unlike the API keys,
   where only a digest survives. *)

type t = {
  id : string;
  key_id : string;                                       (* the owning API key (its record id) *)
  url : string;      [@trim] [@non_empty] [@url] [@max_len 2048]  (* the consumer's endpoint *)
  secret : string;                                       (* the HMAC secret ("whs_…") — see above *)
  every_n : int;                                         (* fire on every Nth click (1 = every click) *)
  created_at : string;                                   (* fixed-width UTC (Stamp.now) *)
}
[@@deriving collection ~name:"hooks"]

(* deliveries + listings are per owning key *)
let () = [%index key_id]

(* "whs_" + 40 hex (160 bits) — a distinct prefix from the API keys, so a leaked value identifies
   itself (`grep -r whs_` finds webhook secrets, `trl_` finds keys) *)
let mint_secret () : string = "whs_" ^ Entropy.hex (Entropy.urandom 20)

(* register + persist in one move: the caller gets the record; the secret rides in it (shown once
   by the route; listings redact it) *)
let register ~(key_id : string) ~(url : string) ~(every_n : int) : t =
  create { id = ""; key_id; url; secret = mint_secret (); every_n; created_at = Stamp.now () }

(* ──── tests ──── *)

let%test "mint_secret: prefixed + 44 chars (whs_ + 40 hex)" =
  let s = mint_secret () in
  String.length s = 44 && String.sub s 0 4 = "whs_"
let%test "two secrets never collide" = mint_secret () <> mint_secret ()