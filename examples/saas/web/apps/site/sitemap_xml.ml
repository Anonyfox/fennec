let access = public

let get = Paw.Sitemap.serve (fun () -> [ Paw.Sitemap.page ~changefreq:"weekly" "/" ])
