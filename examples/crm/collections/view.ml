(* A table view as a URL — the whole state of what you're looking at, so every view is a link you can
   bookmark, share, and come back to with the back button:

     /dens?q=lamp&region=red-canyon&owner=all&sort=-updated&page=2
     /deals?stage=offer&owner=<user id>&sort=-value

     q       search text (name, region, owner, tags — any of them, any case)
     region  a region's slug (region.ml)
     stage   a deal stage's slug (deal.ml) — deals only
     owner   "me" (the default for those who own dens), "all", or a person's user id
     sort    a column key; a leading "-" sorts descending
     page    1, 2, … (25 rows a page)

   Pure and isomorphic: the browser filters a rep's book with this module, and the server re-runs the SAME
   code over the same rows for a bulk action on "all matching" and for an export — so what you saw is
   exactly what the server acts on. A default is never written into the URL ([to_query] is canonical). *)

type dir = Asc | Desc

type t = { q : string; region : string; stage : string; owner : string; sort : string; dir : dir; page : int }

let empty = { q = ""; region = ""; stage = ""; owner = ""; sort = ""; dir = Asc; page = 1 }
let page_size = 25

let of_query (pairs : (string * string) list) : t =
  let get k = match List.assoc_opt k pairs with Some v -> String.trim v | None -> "" in
  let sort, dir =
    match get "sort" with
    | "" -> ("", Asc)
    | s when s.[0] = '-' -> (String.sub s 1 (String.length s - 1), Desc)
    | s -> (s, Asc)
  in
  let page = match int_of_string_opt (get "page") with Some n when n >= 1 -> n | _ -> 1 in
  { q = get "q"; region = get "region"; stage = get "stage"; owner = get "owner"; sort; dir; page }

(* the view as query pairs — what is at its default ("") stays out of the URL *)
let pairs (v : t) =
  [ ("q", v.q); ("region", v.region); ("stage", v.stage); ("owner", v.owner);
    ("sort", if v.sort = "" then "" else (if v.dir = Desc then "-" else "") ^ v.sort);
    ("page", if v.page <= 1 then "" else string_of_int v.page) ]

let to_query v = Fur.Url.query (pairs v)
let href base v = Fur.Url.with_query base (pairs v)

let%fixture lamps = { q = "lamps"; region = "red-canyon"; stage = ""; owner = "all"; sort = "updated"; dir = Desc; page = 3 }

let%test "an address is read into a view and written back, always the same way" =
  of_query [ ("q", " lamps "); ("region", "red-canyon"); ("owner", "all"); ("sort", "-updated"); ("page", "3") ] = lamps
  && to_query lamps = "q=lamps&region=red-canyon&owner=all&sort=-updated&page=3"
  && of_query (List.map (fun pair -> Scanf.sscanf pair "%[^=]=%s" (fun k v -> (k, v))) (String.split_on_char '&' (to_query lamps))) = lamps
  && to_query { empty with q = "rope & pitons" } = "q=rope%20%26%20pitons" && href "/dens" empty = "/dens"

let%test "the first page is not said, and what is no page is the first" =
  to_query empty = "" && List.for_all (fun page -> (of_query [ ("page", page) ]).page = 1) [ "x"; "0" ]

let params = [ "q"; "region"; "stage"; "owner"; "sort"; "page" ]

(* the view the current URL describes — during SSR the request's, in the browser the address bar's
   (reactive: a navigation re-renders whoever read it) *)
let current () = of_query (List.filter_map (fun k -> Option.map (fun v -> (k, v)) (Fur.query k)) params)

(* the view as the target of a bulk action: what it matches, regardless of the page you're on *)
let matching v = to_query { v with page = 1 }

let%test "a bulk action is for the rows of every page" = matching lamps = "q=lamps&region=red-canyon&owner=all&sort=-updated"

(* a click on a column heading: sort by it, or flip it if it already is the sort; back to page 1 *)
let sorted_by key v =
  if v.sort = key then { v with dir = (if v.dir = Asc then Desc else Asc); page = 1 } else { v with sort = key; dir = Asc; page = 1 }

let%test "a click on a heading sorts by it, another one turns it round, from the first page" =
  let once = sorted_by "name" { lamps with page = 4 } in
  let twice = sorted_by "name" once in
  (once.sort, once.dir, once.page) = ("name", Asc, 1) && (twice.sort, twice.dir, twice.page) = ("name", Desc, 1)

(* a changed filter starts over at page 1 *)
let refined f v = { (f v) with page = 1 }

(* ── matching ──────────────────────────────────────────────────────────────────────────────────────── *)

let contains_ci ~needle hay =
  let needle = String.lowercase_ascii needle and hay = String.lowercase_ascii hay in
  let n = String.length needle and h = String.length hay in
  let rec at i = i + n <= h && (String.sub hay i n = needle || at (i + 1)) in
  n = 0 || at 0

let text_matches v fields = v.q = "" || List.exists (contains_ci ~needle:v.q) fields

(* whose rows: [default] is what an empty [owner] means for this person ("me" for those who own dens,
   "all" for a viewer, who owns none) *)
let owner_matches ~me ~default v owner =
  match if v.owner = "" then default else v.owner with "all" -> true | "me" -> owner = me | uid -> owner = uid

(* ── a page of rows ────────────────────────────────────────────────────────────────────────────────── *)

type 'a window = { rows : 'a list; total : int; page : int; pages : int }

let window (v : t) rows =
  let total = List.length rows in
  let pages = max 1 ((total + page_size - 1) / page_size) in
  let page = min v.page pages in
  { rows = List.filteri (fun i _ -> i >= (page - 1) * page_size && i < page * page_size) rows; total; page; pages }

let%test "a window is a page of the rows, and knows how many there are" =
  let rows = List.init 60 Fun.id in
  window { empty with page = 3 } rows = { rows = List.init 10 (( + ) 50); total = 60; page = 3; pages = 3 }
  && (window { empty with page = 9 } rows).page = 3 && window empty ([] : int list) = { rows = []; total = 0; page = 1; pages = 1 }

let ordered v ~default ~(compare_by : string -> 'a -> 'a -> int) rows =
  let key = if v.sort = "" then default else v.sort in
  let c = compare_by key in
  List.stable_sort (fun a b -> if v.dir = Desc then c b a else c a b) rows

let ci a b = compare (String.lowercase_ascii a) (String.lowercase_ascii b)

(* ── the three tables ────────────────────────────────────────────────────────────────────────────────── *)

module Dens = struct
  let keys = [ "name"; "region"; "size"; "owner"; "updated" ]

  let matches ~me ~default v (d : Den.t) =
    text_matches v (d.name :: d.region :: d.owner_handle :: d.tags)
    && (v.region = "" || Region.slug d.region = v.region)
    && owner_matches ~me ~default v d.owner

  let compare_by key (a : Den.t) (b : Den.t) =
    let tie = ci a.name b.name in
    let c =
      match key with
      | "region" -> ci a.region b.region
      | "size" -> compare a.size b.size (* burrow < warren < colony: the enum's order *)
      | "owner" -> ci a.owner_handle b.owner_handle
      | "updated" -> compare a.updated_at b.updated_at
      | _ -> 0
    in
    if c = 0 then tie else c

  (* everything the view shows, in its order — the rows a bulk action or an export acts on *)
  let all ~me ~default v dens = ordered v ~default:"name" ~compare_by (List.filter (matches ~me ~default v) dens)
end

let%fixture den ?(region = "North Rim") ?(size = Den.Burrow) ?(tags = []) ?(owner = "u-rumi") ?(handle = "rumi") ~updated name : Den.t =
  { id = "d-" ^ name; name; region; size; tags; phone = ""; owner; owner_handle = handle; batch = ""; created_at = 0.; updated_at = updated }

let%fixture dens () =
  [ den "Den of Thorns" ~tags:[ "rope"; "lamps" ] ~updated:3.; den "Rust Arch" ~region:"Red Canyon" ~size:Den.Warren ~tags:[ "rope" ] ~updated:1.;
    den "Salt Cellar" ~region:"Salt Flats" ~size:Den.Colony ~owner:"u-kit" ~handle:"kit" ~updated:2. ]

let%test_unit "whose dens, and which" =
  let is what ?(me = "u-rumi") ?(default = "me") v names =
    Hunt_unit.check what (List.map (fun (d : Den.t) -> d.name) (Dens.all ~me ~default v (dens ())) = names)
  in
  let everyone = { empty with owner = "all" } in
  is "one's own, unless it is said" empty [ "Den of Thorns"; "Rust Arch" ];
  is "all of them, for who has none" ~me:"u-ash" ~default:"all" empty [ "Den of Thorns"; "Rust Arch"; "Salt Cellar" ];
  is "everybody's" everyone [ "Den of Thorns"; "Rust Arch"; "Salt Cellar" ];
  is "somebody's" { empty with owner = "u-kit" } [ "Salt Cellar" ];
  is "a tag, in capitals" { empty with q = "LAMPS" } [ "Den of Thorns" ];
  is "a region that is typed" { everyone with q = "canyon" } [ "Rust Arch" ];
  is "an owner that is typed" { everyone with q = "kit" } [ "Salt Cellar" ];
  is "a region that is chosen" { empty with region = "red-canyon" } [ "Rust Arch" ];
  is "the largest first" { everyone with sort = "size"; dir = Desc } [ "Salt Cellar"; "Rust Arch"; "Den of Thorns" ];
  is "the one that waits longest first" { everyone with sort = "updated" } [ "Rust Arch"; "Salt Cellar"; "Den of Thorns" ]

(* the people of the book: each read beside its den ([den_of] — the dens this person sees), so the table
   searches, filters and sorts by the den's name and region too *)
module Foxes = struct
  let keys = [ "name"; "title"; "den"; "region"; "owner" ]

  let den_field den_of (f : Fox.t) pick = match den_of f.den with Some (d : Den.t) -> pick d | None -> ""

  let matches ~me ~default ~den_of v (f : Fox.t) =
    let on = den_field den_of f in
    text_matches v [ f.name; f.email; f.title; on (fun d -> d.name) ]
    && (v.region = "" || Region.slug (on (fun d -> d.region)) = v.region)
    && owner_matches ~me ~default v f.owner

  let compare_by ~den_of key (a : Fox.t) (b : Fox.t) =
    let on = den_field den_of in
    let tie = ci a.name b.name in
    let c =
      match key with
      | "title" -> ci a.title b.title
      | "den" -> ci (on a (fun d -> d.name)) (on b (fun d -> d.name))
      | "region" -> ci (on a (fun d -> d.region)) (on b (fun d -> d.region))
      | "owner" -> ci (on a (fun d -> d.owner_handle)) (on b (fun d -> d.owner_handle))
      | _ -> 0
    in
    if c = 0 then tie else c

  let all ~me ~default ~den_of v foxes =
    ordered v ~default:"name" ~compare_by:(compare_by ~den_of) (List.filter (matches ~me ~default ~den_of v) foxes)
end

let%test_unit "the people, found also by their den" =
  let dens = dens () in
  let fox name title (d : Den.t) : Fox.t = { id = "f-" ^ name; den = d.id; name; email = ""; title; owner = d.owner; batch = ""; created_at = 0. } in
  let people = List.map2 (fun (name, title) den -> fox name title den) [ ("Iska", "Quartermaster"); ("Pell", "Buyer"); ("Tamsin", "Owner") ] dens in
  let den_of id = List.find_opt (fun (d : Den.t) -> d.id = id) dens in
  let is what v names = Hunt_unit.check what (List.map (fun (f : Fox.t) -> f.name) (Foxes.all ~me:"u-rumi" ~default:"me" ~den_of v people) = names) in
  is "of one's own dens" empty [ "Iska"; "Pell" ];
  is "by the name of the den" { empty with q = "thorns" } [ "Iska" ];
  is "by their title" { empty with q = "buyer" } [ "Pell" ];
  is "by the region of the den" { empty with owner = "all"; region = "salt-flats" } [ "Tamsin" ];
  is "in the order of the dens" { empty with owner = "all"; sort = "den"; dir = Desc } [ "Tamsin"; "Pell"; "Iska" ]

module Deals = struct
  let keys = [ "title"; "den"; "stage"; "value"; "owner"; "touched" ]

  let stage_rank (s : Deal.stage) =
    let rec find i = function [] -> i | x :: rest -> if x = s then i else find (i + 1) rest in
    find 0 Deal.stages

  let matches ~me ~default v (d : Deal.t) =
    text_matches v [ d.title; d.den_name; d.owner_handle ]
    && (v.stage = "" || Deal.stage_slug d.stage = v.stage)
    && owner_matches ~me ~default v d.owner

  let compare_by key (a : Deal.t) (b : Deal.t) =
    let tie = ci a.title b.title in
    let c =
      match key with
      | "den" -> ci a.den_name b.den_name
      | "stage" -> compare (stage_rank a.stage) (stage_rank b.stage)
      | "value" -> compare a.value b.value
      | "owner" -> ci a.owner_handle b.owner_handle
      | "touched" -> compare a.touched_at b.touched_at
      | _ -> 0
    in
    if c = 0 then tie else c

  let all ~me ~default v deals = ordered v ~default:"title" ~compare_by (List.filter (matches ~me ~default v) deals)
end
