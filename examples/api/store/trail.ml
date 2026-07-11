(* A trail — one short link. The data ground truth: [@@deriving collection] turns the ONE shape into
   the typed Fields, the codec, the model methods, and the $jsonSchema the database enforces on every
   write (the codec IS the validation — an invalid trail cannot be stored).

   [slug] is the permanent key (the /t/:slug URL); uniquely indexed, so a create on a taken slug is a
   duplicate-key error the route answers as 409. [clicks]/[last_click] are the denormalized stats the
   redirect maintains — a GET on a trail reads them with no aggregation. *)

type t = {
  id : string;
  slug : string;       [@trim] [@non_empty] [@max_len 64]
  url : string;        [@trim] [@non_empty] [@url] [@max_len 2048]  (* the redirect target *)
  key_id : string;                                                  (* the creating API key — whose
                                                                       webhooks a click fires *)
  created_at : string;                                              (* fixed-width UTC (Stamp.now) *)
  clicks : int;                                                     (* total clicks, live counter *)
  last_click : string;                                              (* "" = never clicked *)
  deleted : bool;      (* a TOMBSTONE, not a removal: DELETE answers 410 forever after, and the slug
                          stays reserved — reusing it would silently re-target every link already in
                          the wild (the classic shortener resurrection bug). *)
}
[@@deriving collection ~name:"trails"]

(* the permanent key — unique, and the redirect's one indexed point-read *)
let () = [%index unique slug]

(* a generated slug: 8 hex chars (32 bits) — short enough to share, retried on the rare collision *)
let gen_slug () = Entropy.hex (Entropy.urandom 4)

(* a CUSTOM slug must use the same alphabet a generated one does (plus '-'), so every trail URL is
   equally safe to paste anywhere: 1..64 of [a-z0-9-]. *)
let valid_slug (s : string) : bool =
  s <> "" && String.length s <= 64
  && String.for_all (fun c -> (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') || c = '-') s

(* ──── tests ──── *)

let%test "gen_slug: 8 lowercase hex chars, valid by its own rule" =
  let s = gen_slug () in
  String.length s = 8 && valid_slug s
let%test "valid_slug accepts the plain shapes" = valid_slug "team-offsite" && valid_slug "a" && valid_slug "x2"
let%test "valid_slug rejects empty, uppercase, slashes, spaces, overlong" =
  (not (valid_slug "")) && (not (valid_slug "Nope")) && (not (valid_slug "a/b"))
  && (not (valid_slug "a b"))
  && not (valid_slug (String.make 65 'a'))
