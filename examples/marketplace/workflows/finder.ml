(* Finder — search. Search IS the product on the demand side. A search is a typed value parsed from the URL
   (/search?q=&region=&type=&remote=1&min=40), so the URL carries the whole state — shareable,
   bookmarkable, and a saved search is literally that query string kept server-side.

   The typed filters (region, den type, remote, salary floor) run as ONE indexed query over the live
   listings, freshest first; the free text [q] then narrows in memory (every word must appear in the
   title, the org or the summary). Facet counts are computed the honest way: each facet counts over the
   results of every OTHER filter, so the numbers say what a click would give. A malformed parameter is
   ignored — a search URL never errors. *)

type t = {
  q : string;
  region : Listing.region option;
  den_type : Listing.den_type option;
  remote : bool;
  min_k : int option; (* salary floor, thousands of acorns: a listing qualifies when its band reaches it *)
}

let empty = { q = ""; region = None; den_type = None; remote = false; min_k = None }
let is_empty t = t = empty

(* the salary floors the facet offers *)
let floors = [ 20; 40; 60; 80 ]

let of_lookup (get : string -> string option) =
  let s k = Option.value (get k) ~default:"" in
  { q = String.trim (s "q");
    region = Listing.region_of_slug (s "region");
    den_type = Listing.den_type_of_slug (s "type");
    remote = s "remote" = "1";
    min_k = (match int_of_string_opt (s "min") with Some k when List.mem k floors -> Some k | _ -> None) }

let of_query qs = let pairs = Paw.Http.parse_query qs in of_lookup (fun k -> List.assoc_opt k pairs)

(* canonical: fixed key order, empty filters left out — so equal searches have equal strings *)
let to_pairs t =
  List.filter_map Fun.id
    [ (if t.q = "" then None else Some ("q", t.q));
      Option.map (fun r -> ("region", Listing.region_slug r)) t.region;
      Option.map (fun d -> ("type", Listing.den_type_slug d)) t.den_type;
      (if t.remote then Some ("remote", "1") else None);
      Option.map (fun k -> ("min", string_of_int k)) t.min_k ]

let to_query t = to_pairs t |> List.map (fun (k, v) -> k ^ "=" ^ Paw.Http.percent_encode v) |> String.concat "&"
let href t = match to_query t with "" -> "/search" | q -> "/search?" ^ q

(* a search in words — the saved-search label and the digest's headings *)
let describe t =
  let parts =
    List.filter_map Fun.id
      [ (if t.q = "" then None else Some ("“" ^ t.q ^ "”"));
        Option.map Listing.den_type_label t.den_type;
        Option.map Listing.region_label t.region;
        (if t.remote then Some "remote-friendly" else None);
        Option.map (fun k -> Printf.sprintf "%dk+ acorns" k) t.min_k ]
  in
  match parts with [] -> "Every den" | ps -> String.concat " · " ps

(* ── the indexed half ───────────────────────────────────────────────────────────────────────────── *)

type dim = Region | Type | Remote | Floor

let filters ?except ?since t =
  let skip d = except = Some d in
  Listing.([%q status = Published])
  @ (match t.region with Some r when not (skip Region) -> Listing.([%q region = r]) | _ -> [])
  @ (match t.den_type with Some d when not (skip Type) -> Listing.([%q den_type = d]) | _ -> [])
  @ (if t.remote && not (skip Remote) then Listing.([%q remote = true]) else [])
  @ (match t.min_k with Some k when not (skip Floor) -> let a = k * 1000 in Listing.([%q salary_max >= a]) | _ -> [])
  @ match since with Some s -> Listing.([%q published_at > s]) | None -> []

(* ── the text half ──────────────────────────────────────────────────────────────────────────────── *)

let contains hay needle =
  let n = String.length needle and h = String.length hay in
  let rec go i = i + n <= h && (String.sub hay i n = needle || go (i + 1)) in
  n = 0 || go 0

let words q = String.split_on_char ' ' (String.lowercase_ascii q) |> List.filter (( <> ) "")

let text_match t (l : Listing.t) =
  let hay = String.lowercase_ascii (l.title ^ " " ^ l.org_name ^ " " ^ l.summary) in
  List.for_all (contains hay) (words t.q)

let fetch ?except ?since t =
  Listing.where ~sort:Listing.([%sort published_at desc]) (filters ?except ?since t) |> List.filter (text_match t)

(* the results, freshest first; [since] keeps only what was published after it (the digest) *)
let run ?since t = fetch ?since t

(* ── facets ─────────────────────────────────────────────────────────────────────────────────────── *)

type facets = {
  regions : (Listing.region * int) list;
  types : (Listing.den_type * int) list;
  remote : int;
  floors : (int * int) list;
}

let count_by f xs v = List.length (List.filter (fun x -> f x = v) xs)

let facets_of ~by_region ~by_type ~by_remote ~by_floor =
  { regions = List.map (fun r -> (r, count_by (fun (l : Listing.t) -> l.region) by_region r)) Listing.regions;
    types = List.map (fun d -> (d, count_by (fun (l : Listing.t) -> l.den_type) by_type d)) Listing.den_types;
    remote = List.length (List.filter (fun (l : Listing.t) -> l.remote) by_remote);
    floors = List.map (fun k -> (k, List.length (List.filter (fun (l : Listing.t) -> l.salary_max >= k * 1000) by_floor))) floors }

let facets t =
  facets_of ~by_region:(fetch ~except:Region t) ~by_type:(fetch ~except:Type t) ~by_remote:(fetch ~except:Remote t)
    ~by_floor:(fetch ~except:Floor t)

(* ── zero-result grace: the searches one step looser, each with what it would find ──────────────── *)

let loosenings t =
  List.filter_map Fun.id
    [ (if t.q = "" then None else Some ("without “" ^ t.q ^ "”", { t with q = "" }));
      Option.map (fun r -> ("anywhere, not just " ^ Listing.region_label r, { t with region = None })) t.region;
      Option.map (fun d -> ("any den type, not just " ^ Listing.den_type_label d, { t with den_type = None })) t.den_type;
      (if t.remote then Some ("on-site dens too", { t with remote = false }) else None);
      Option.map (fun k -> (Printf.sprintf "any salary, not just %dk+" k, { t with min_k = None })) t.min_k ]

let suggestions t = loosenings t |> List.map (fun (label, t') -> (label, t', List.length (run t'))) |> List.filter (fun (_, _, n) -> n > 0)

let%test "a search URL round-trips through its canonical query" =
  let t = of_query "type=contract&q=night+watch&remote=1&region=oasis&min=40" in
  t = { q = "night watch"; region = Some Oasis; den_type = Some Contract; remote = true; min_k = Some 40 }
  && to_query t = "q=night%20watch&region=oasis&type=contract&remote=1&min=40"
  && of_query (to_query t) = t

let%test "malformed parameters are ignored, never an error" =
  of_query "region=atlantis&type=&min=37&remote=yes&q=%20%20" = empty && href empty = "/search"

(* a live listing to test against — every field set, the interesting ones by label *)
let%fixture sample ?(title = "Den keeper") ?(org_name = "Oasis Works") ?(summary = "Keep the den") ?(region = Listing.Oasis)
    ?(den_type = Listing.Full_time) ?(remote = false) ?(salary_max = 40_000) () : Listing.t =
  { id = ""; slug = "s"; org = "o"; org_name; title; summary; description = "d"; region; den_type; remote;
    salary_min = 1; salary_max; status = Published; reason = ""; posted_by = "u"; created_at = 0.;
    published_at = 0.; renew_mailed = false; history = [] }

let%test "free text needs every word, in title, org or summary, any case" =
  let l = sample ~title:"Night Watch" ~summary:"Guard the wells" () in
  let m q = text_match { empty with q } l in
  m "night" && m "WATCH oasis" && m "wells" && (not (m "night cook")) && m ""

let%test "each facet counts over the OTHER filters (what a click would give)" =
  let mk region den_type remote salary_max = sample ~region ~den_type ~remote ~salary_max () in
  let all = [ mk Oasis Contract true 50_000; mk Oasis Full_time false 30_000; mk Erg Contract false 90_000 ] in
  let f = facets_of ~by_region:all ~by_type:all ~by_remote:all ~by_floor:all in
  List.assoc Listing.Oasis f.regions = 2 && List.assoc Listing.Contract f.types = 2 && f.remote = 1
  && List.assoc 40 f.floors = 2 && List.assoc 80 f.floors = 1

let%test "zero-result grace offers one step looser per active filter" =
  List.map fst (loosenings { empty with q = "cook"; remote = true })
  = [ "without “cook”"; "on-site dens too" ]
  && describe { empty with region = Some Wadi; min_k = Some 60 } = "Wadi country · 60k+ acorns"
