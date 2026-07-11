(* One recorded click — the raw material for per-trail stats (the referrer tally). The redirect
   inserts one of these per hit; reads GROUP them at query time (no aggregation table to drift).
   [referrer] is the Referer header's value, "" for a direct hit. *)

type t = {
  id : string;
  slug : string;      (* the trail it belongs to *)
  referrer : string;  (* "" = direct *)
  at : string;        (* fixed-width UTC (Stamp.now) *)
}
[@@deriving collection ~name:"clicks"]

(* every stats read is per-trail *)
let () = [%index slug]
