(* An article in The Burrow Post — the data ground truth (the non-web core, a peer of web/). ONE Sift
   shape: [@@deriving collection] turns it into the typed Fields, the codec, and the reactive collection
   (+ its $jsonSchema, which the database enforces on every write). The codec IS the validation — an
   invalid article cannot be stored.

   Isomorphic: the SAME module links into the server AND every jsoo bundle, so a page reads it live with
   [open Article; find ~where:[%q draft = false] ()] — SSR-populated from the publication seed, then live
   over the socket. Writes go through methods (web/methods), never the client directly (read-only-by-decree).

   [slug] is the permanent URL key: generated once from the title at first save, NEVER regenerated on edit,
   and uniquely indexed. [published_at] is a fixed-width UTC stamp so it sorts lexically; "" means never
   published. [draft] is the visibility gate — the public publication filters it server-side (drafts never
   cross the wire), and the public pages query it too. *)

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

(* how many articles per feed page (shared by the server + the client Feed component) *)
let page_size = 5

(* TEMP (R1): the desk still SSR-seeds via these codecs; R2 moves the desk to typed methods and drops them. *)
let list_codec = Sift.list codec
let opt_codec = Sift.option codec
