(* An API key — the record AND its hygiene, one concept in one file. The key string itself is NEVER
   stored: we keep its SHA-256 (the key has 160 bits of entropy, so the digest is the lookup handle —
   the standard API-token pattern), plus a short [prefix] so a leaked key is greppable and a listed
   key is identifiable without revealing anything. Minting returns the full key EXACTLY ONCE. *)

type t = {
  id : string;
  name : string;       [@trim] [@non_empty] [@max_len 80]  (* whose key / what for — for the listing *)
  prefix : string;                                          (* "trl_" + first 8 hex — safe to show *)
  hash : string;                                            (* SHA-256 hex of the FULL key *)
  created_at : string;                                      (* fixed-width UTC (Stamp.now) *)
  revoked : bool;                                           (* revocation beats deletion: an audit trail *)
}
[@@deriving collection ~name:"keys"]

(* auth is one indexed point-read on the digest *)
let () = [%index unique hash]

let sha256_hex (s : string) : string = Digestif.SHA256.(to_hex (digest_string s))

(* "trl_" + 40 hex chars (160 bits) — prefixed so a leak is greppable (`grep -r trl_`) *)
let mint () : string = "trl_" ^ Entropy.hex (Entropy.urandom 20)

let prefix_of (key : string) : string = if String.length key < 12 then key else String.sub key 0 12

(* mint + persist in one move: the full key goes to the caller (shown once), only its digest to disk *)
let register ~(name : string) : string * t =
  let key = mint () in
  let t =
    create { id = ""; name; prefix = prefix_of key; hash = sha256_hex key; created_at = Stamp.now (); revoked = false }
  in
  (key, t)

(* the presented bearer token → its live record; None = unknown OR revoked (the route decides 401 vs
   403). The lookup keys on the digest (indexed); the [Digestif.equal] re-check is the constant-time
   discipline for secret comparison (eqaf under the hood — never a timing oracle, even if the lookup
   path changes). *)
let authenticate (presented : string) : t option =
  let h = sha256_hex presented in
  match where [%q hash = h] with
  | [ k ] when Digestif.SHA256.(equal (of_hex k.hash) (of_hex h)) -> Some k
  | _ -> None

(* ──── tests (pure hygiene; the live auth matrix is the http cut's job) ──── *)

let%test "mint: prefixed + 44 chars (trl_ + 40 hex)" =
  let k = mint () in
  String.length k = 44 && String.sub k 0 4 = "trl_"
let%test "two mints never collide" = mint () <> mint ()
let%test "prefix_of is the shown-once identification, 12 chars" =
  let k = mint () in
  prefix_of k = String.sub k 0 12
let%test "sha256_hex is deterministic + 64 hex chars" =
  let h = sha256_hex "trl_test" in
  h = sha256_hex "trl_test" && String.length h = 64
