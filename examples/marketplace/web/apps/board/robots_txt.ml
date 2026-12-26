let access = public

let closed = [ "/apply/"; "/applications"; "/searches"; "/dashboard"; "/post"; "/org"; "/listings/"; "/cv/"; "/login"; "/join" ]

let get ~conn () =
  let lines = ("User-agent: *" :: List.map (( ^ ) "Disallow: ") closed) @ [ "Sitemap: " ^ Paw.Url.absolute "/sitemap.xml"; "" ] in
  Conn.text conn (String.concat "\n" lines)
