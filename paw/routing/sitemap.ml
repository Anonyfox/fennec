(* sitemaps.org protocol 0.9: a <urlset> of <url><loc/><lastmod/>…</url>, XML-escaped, ≤ 50 000 URLs *)

type entry = { loc : string; modified : float option; changefreq : string option; priority : float option }

let page ?modified ?changefreq ?priority loc =
  { loc; modified; changefreq; priority = Option.map (fun p -> Float.max 0.0 (Float.min 1.0 p)) priority }

let max_urls = 50_000

let escape s =
  let b = Buffer.create (String.length s + 8) in
  String.iter
    (function
      | '&' -> Buffer.add_string b "&amp;" | '<' -> Buffer.add_string b "&lt;" | '>' -> Buffer.add_string b "&gt;"
      | '"' -> Buffer.add_string b "&quot;" | '\'' -> Buffer.add_string b "&apos;" | c -> Buffer.add_char b c)
    s;
  Buffer.contents b

(* W3C datetime, date precision (UTC) — what every engine reads *)
let day t = let tm = Unix.gmtime t in Printf.sprintf "%04d-%02d-%02d" (tm.tm_year + 1900) (tm.tm_mon + 1) tm.tm_mday

let is_absolute s =
  let pre p = String.length s >= String.length p && String.sub s 0 (String.length p) = p in
  pre "http://" || pre "https://"

let render ?endpoint entries =
  let b = Buffer.create 4096 in
  Buffer.add_string b {|<?xml version="1.0" encoding="UTF-8"?>|};
  Buffer.add_string b "\n";
  Buffer.add_string b {|<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">|};
  Buffer.add_string b "\n";
  List.iteri
    (fun i e ->
      if i < max_urls then begin
        let loc = if is_absolute e.loc then Paw_path.address e.loc else Url.absolute ?endpoint e.loc in
        Buffer.add_string b "<url><loc>";
        Buffer.add_string b (escape loc);
        Buffer.add_string b "</loc>";
        Option.iter (fun t -> Buffer.add_string b ("<lastmod>" ^ day t ^ "</lastmod>")) e.modified;
        Option.iter (fun f -> Buffer.add_string b ("<changefreq>" ^ escape f ^ "</changefreq>")) e.changefreq;
        Option.iter (fun p -> Buffer.add_string b (Printf.sprintf "<priority>%.1f</priority>" p)) e.priority;
        Buffer.add_string b "</url>\n"
      end)
    entries;
  Buffer.add_string b "</urlset>\n";
  Buffer.contents b

let serve ?endpoint entries c =
  Conn.respond c (Http.respond ~content_type:"application/xml; charset=utf-8" (render ?endpoint (entries ())))

let contains hay needle =
  let n = String.length needle and h = String.length hay in
  let rec go i = i + n <= h && (String.sub hay i n = needle || go (i + 1)) in
  go 0

let%test "a urlset of absolute, escaped URLs with their dates" =
  let x = render [ page ~modified:0. "/job/a&b"; page ~changefreq:"daily" ~priority:3.0 "https://cdn.example/x" ] in
  contains x {|<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">|}
  && contains x "<loc>http://localhost/job/a&amp;b</loc><lastmod>1970-01-01</lastmod>"
  && contains x "<loc>https://cdn.example/x</loc><changefreq>daily</changefreq><priority>1.0</priority>"

let%test "capped at the protocol's 50 000 URLs [budget 250ms: renders the full 50 000-URL protocol cap]" =
  let x = render (List.init (max_urls + 3) (fun i -> page ("/p" ^ string_of_int i))) in
  let rec count i n = match String.index_from_opt x i '<' with
    | Some j when j + 5 <= String.length x && String.sub x j 5 = "<url>" -> count (j + 1) (n + 1)
    | Some j -> count (j + 1) n | None -> n in
  count 0 0 = max_urls

let%test "serve answers XML, built per request" =
  let n = ref 0 in
  let h = serve (fun () -> incr n; [ page "/" ]) in
  let c = h (Conn.make (Http.make_request ~meth:Http.GET ~path:"/sitemap.xml" ())) in
  let r = Option.get (Conn.resp c) in
  ignore (h (Conn.make (Http.make_request ~meth:Http.GET ~path:"/sitemap.xml" ())));
  r.status = 200 && List.filter (fun (k, _) -> k = "content-type") r.headers = [ ("content-type", "application/xml; charset=utf-8") ]
  && contains r.body "<loc>http://localhost/</loc>" && !n = 2
