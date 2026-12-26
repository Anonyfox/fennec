(* The newest articles as RSS 2.0. Its addresses are those of the host that was asked, so it is right behind any domain. *)

let access = public

let escaped text =
  let b = Buffer.create (String.length text) in
  String.iter
    (function
      | '&' -> Buffer.add_string b "&amp;"
      | '<' -> Buffer.add_string b "&lt;"
      | '>' -> Buffer.add_string b "&gt;"
      | c -> Buffer.add_char b c)
    text;
  Buffer.contents b

let item ~site (a : Article.t) =
  let url = site ^ Paths.Press.post_slug ~slug:a.slug in
  Printf.sprintf
    "<item><title>%s</title><link>%s</link><guid isPermaLink=\"true\">%s</guid><pubDate>%s</pubDate><description>%s</description></item>\n"
    (escaped a.title) url url (Dates.rfc822 a.published_at) (escaped (Markdown.excerpt ~words:40 a.body))

let feed ~site articles =
  Printf.sprintf
    {|<?xml version="1.0" encoding="UTF-8"?>
<rss version="2.0"><channel>
<title>The Burrow Post</title>
<link>%s/</link>
<description>news from under the sand</description>
%s</channel></rss>
|}
    site
    (String.concat "" (List.map (item ~site) articles))

let get ~conn () =
  let articles = Pulse.find Article.collection ~where:Article.([%q draft = false]) ~sort:Article.([%sort published_at desc]) ~limit:20 () in
  feed ~site:(Conn.scheme conn ^ "://" ^ Conn.host conn) articles
  |> fun xml -> Paw.send ~content_type:"application/rss+xml; charset=utf-8" ~headers:[ ("cache-control", "max-age=1800") ] xml conn
