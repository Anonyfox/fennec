(* An article in The Burrow Post — the data ground truth. ONE Sift shape: [@@deriving collection] turns it
   into the codec (client-safe), the typed Fields handles, and the collection (+ its $jsonSchema, which the
   database enforces on every write). The codec IS the validation — an invalid article cannot be stored.

   Shared verbatim by the server (queries + writes) and the JS bundles (the editor form, and the browser's
   decode of the SSR seed). The server-only query helpers (published/by_slug/…) that touch the DB do NOT
   live here — they live in the SSR fetchers (stripped from the bundle) — so this module stays client-safe.

   [slug] is the permanent URL key: generated once from the title at first save, NEVER regenerated on edit
   (see the desk handler), and uniquely indexed. [published_at] is a fixed-width UTC stamp so it sorts
   lexically; "" means never published. [draft] gates every public query — see the drafts-never-leak test. *)

type t = {
  id : string;
  slug : string;        [@trim] [@non_empty] [@max_len 120]
  title : string;       [@trim] [@non_empty] [@max_len 140]
  body : string;        [@trim]                                (* markdown source *)
  tags : string list;
  author : string;      [@trim] [@non_empty]                  (* an author handle, e.g. "vera" *)
  hero : string;                                              (* a hero image URL; "" = none *)
  published_at : string;                                      (* "YYYY-MM-DD HH:MM:SS" UTC; "" = never *)
  draft : bool;
}
[@@deriving collection ~name:"articles"]

(* co-located indexes, reconciled at boot: slug is the unique permanent key; published_at orders feeds *)
let () = [%index slug]
let () = [%index published_at]
