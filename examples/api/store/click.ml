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

(* The tally key: the referring PAGE's host ("" = direct). Full referrer URLs would fragment the
   report (a distinct ?id= per item); the host answers the question the tally exists for — where do
   hops come from? Tolerates scheme-less values and never raises on junk. *)
let host_of_referrer (r : string) : string =
  if r = "" then ""
  else
    let after_scheme =
      match String.index_opt r ':' with
      | Some i when i + 2 < String.length r && r.[i + 1] = '/' && r.[i + 2] = '/' ->
        String.sub r (i + 3) (String.length r - i - 3)
      | _ -> r
    in
    let stop = [ '/'; ':'; '?'; '#' ] in
    let n = String.length after_scheme in
    let rec cut i = if i >= n || List.mem after_scheme.[i] stop then i else cut (i + 1) in
    String.sub after_scheme 0 (cut 0)

(* ──── tests ──── *)

let%test "host_of_referrer: full URLs collapse to the host" =
  host_of_referrer "https://news.example.org/item?id=42" = "news.example.org"
  && host_of_referrer "http://a.b/x" = "a.b"
let%test "host_of_referrer: ports and bare hosts" =
  host_of_referrer "https://h:8080/p" = "h" && host_of_referrer "example.com/page" = "example.com"
let%test "host_of_referrer: direct + junk never raise" =
  host_of_referrer "" = "" && host_of_referrer "://" = "" && host_of_referrer "https://" = ""
