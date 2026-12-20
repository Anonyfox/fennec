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

(* percent-encode a query value (RFC 3986 unreserved stays as is) *)
let encode s =
  let b = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      match c with
      | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '-' | '_' | '.' | '~' -> Buffer.add_char b c
      | c -> Buffer.add_string b (Printf.sprintf "%%%02X" (Char.code c)))
    s;
  Buffer.contents b

let to_query (v : t) : string =
  [ ("q", v.q); ("region", v.region); ("stage", v.stage); ("owner", v.owner);
    ("sort", if v.sort = "" then "" else (if v.dir = Desc then "-" else "") ^ v.sort);
    ("page", if v.page <= 1 then "" else string_of_int v.page) ]
  |> List.filter (fun (_, x) -> x <> "")
  |> List.map (fun (k, x) -> k ^ "=" ^ encode x)
  |> String.concat "&"

let href base v = match to_query v with "" -> base | q -> base ^ "?" ^ q

let params = [ "q"; "region"; "stage"; "owner"; "sort"; "page" ]

(* the view the current URL describes — during SSR the request's, in the browser the address bar's
   (reactive: a navigation re-renders whoever read it) *)
let current () = of_query (List.filter_map (fun k -> Option.map (fun v -> (k, v)) (Fur.query k)) params)

(* the view as the target of a bulk action: what it matches, regardless of the page you're on *)
let matching v = to_query { v with page = 1 }

(* a click on a column heading: sort by it, or flip it if it already is the sort; back to page 1 *)
let sorted_by key v =
  if v.sort = key then { v with dir = (if v.dir = Asc then Desc else Asc); page = 1 } else { v with sort = key; dir = Asc; page = 1 }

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

let ordered v ~default ~(compare_by : string -> 'a -> 'a -> int) rows =
  let key = if v.sort = "" then default else v.sort in
  let c = compare_by key in
  List.stable_sort (fun a b -> if v.dir = Desc then c b a else c a b) rows

let ci a b = compare (String.lowercase_ascii a) (String.lowercase_ascii b)

(* ── the three tables ────────────────────────────────────────────────────────────────────────────────── *)

module Dens = struct
  let keys = [ "name"; "region"; "size"; "owner"; "updated" ]

  (* burrow < warren < colony *)
  let size_rank s =
    let rec find i = function [] -> i | x :: rest -> if x = s then i else find (i + 1) rest in
    find 0 Den.sizes

  let matches ~me ~default v (d : Den.t) =
    text_matches v (d.name :: d.region :: d.owner_handle :: d.tags)
    && (v.region = "" || Region.slug d.region = v.region)
    && owner_matches ~me ~default v d.owner

  let compare_by key (a : Den.t) (b : Den.t) =
    let tie = ci a.name b.name in
    let c =
      match key with
      | "region" -> ci a.region b.region
      | "size" -> compare (size_rank a.size) (size_rank b.size)
      | "owner" -> ci a.owner_handle b.owner_handle
      | "updated" -> compare a.updated_at b.updated_at
      | _ -> 0
    in
    if c = 0 then tie else c

  (* everything the view shows, in its order — the rows a bulk action or an export acts on *)
  let all ~me ~default v dens = ordered v ~default:"name" ~compare_by (List.filter (matches ~me ~default v) dens)
end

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
