let access = public

let get ~conn () = Conn.text conn ("User-agent: *\nAllow: /\nSitemap: " ^ Paw.Url.absolute "/sitemap.xml" ^ "\n")
