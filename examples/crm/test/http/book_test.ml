(* The book over HTTP: a signed-in page is SERVER-RENDERED as the person reading it (their rows are in the
   first frame, nobody else's) and marked private; a table view is its URL; the export is that view as a
   spreadsheet; a den typed in by hand lands with its flash. *)
open Fennec_hunt.Http

let%http "the book, as each person sees it" =
 fun () ->
  check "a rep's first frame holds their patch — and nobody else's" (fun () ->
      Bb.sign_in "rumi";
      (* Salt Cellar is kit's: not in the table, and not in the page's data either — it never left the server *)
      get "/dens" ~expect:[ status 200; body_contains "Den of Thorns"; body_contains "Ochre Steps"; body_not_contains "Salt Cellar";
                            header_is "cache-control" "private" ]);

  check "a rep's people are the people of their patch" (fun () ->
      Bb.sign_in "rumi";
      get "/foxes" ~expect:[ status 200; body_contains {|data-view="foxes"|}; body_contains "Den of Thorns"; body_not_contains "Salt Cellar" ];
      Bb.sign_in "mara";
      (* a manager's page carries the whole book's data; what the VIEW shows is read off the table *)
      get "/foxes" ~query:[ ("owner", "all"); ("q", "thorns") ] ~expect:[ status 200; body_contains {|data-total="2"|} ]);

  check "the dashboard paints the person's own numbers server-side" (fun () ->
      Bb.sign_in "kit";
      get "/" ~expect:[ status 200; body_contains "Good"; body_contains "kit"; body_contains "open deals" ]);

  (* the page carries every row its reader may see (the live data), so what the VIEW shows is read off the
     table itself: how many rows it counts *)
  check "a view is its URL: search, region, owner, sort, page" (fun () ->
      Bb.sign_in "mara";
      get "/dens" ~query:[ ("owner", "all"); ("q", "thorns") ] ~expect:[ body_contains {|data-total="1"|}; body_contains "Den of Thorns" ];
      get "/dens" ~query:[ ("owner", "all"); ("region", "oasis-belt") ] ~expect:[ body_contains {|data-total="7"|}; body_contains "Mirage Inn" ];
      get "/dens" ~query:[ ("q", "thorns") ] ~expect:[ body_contains "No dens match" ] (* mara's own patch has no Thorns *);
      get "/dens" ~query:[ ("owner", "all"); ("page", "2") ] ~expect:[ body_contains "Page 2 of 2" ];
      get "/deals" ~query:[ ("owner", "all"); ("stage", "lost") ] ~expect:[ status 200; body_contains {|data-total="2"|} ]);

  check "the export is the view, every page of it, as a spreadsheet" (fun () ->
      Bb.sign_in "mara";
      get "/export.csv" ~query:[ ("owner", "all"); ("region", "salt-flats") ]
        ~expect:[ status 200; content_type "text/csv"; header_contains "content-disposition" "burrowbook-dens.csv";
                  body_contains "name,region,size,owner,tags,phone,contact,email,title"; body_contains "Salt Cellar";
                  body_not_contains "Den of Thorns" ]);

  check "a rep's export is their patch" (fun () ->
      Bb.sign_in "rumi";
      get "/export.csv" ~query:[ ("owner", "all") ] ~expect:[ status 200; body_contains "Den of Thorns"; body_not_contains "Salt Cellar" ]);

  (* exactly what a rep's form posts: no owner — the picker is a manager's *)
  check "a den typed in by hand: refused at its field, then in the book with a flash" (fun () ->
      Bb.sign_in "rumi";
      let t = Bb.token "/new" in
      post "/new" ~form:[ ("_csrf_token", t); ("name", "Den of Thorns"); ("region", "North Rim"); ("size", "burrow"); ("tags", ""); ("phone", "") ]
        ~expect:[ status 422; body_contains "already a den called Den of Thorns" ];
      post "/new" ~form:[ ("_csrf_token", t); ("name", "Lantern Hollow"); ("region", "North Rim"); ("size", "burrow"); ("tags", "rope"); ("phone", "") ]
        ~expect:[ status 302; header_contains "location" "/dens/" ];
      get (header "location") ~expect:[ status 200; body_contains "Lantern Hollow is in the book" ];
      (* Rails' rule: the flash is for the page it lands on, and gone after *)
      get "/dens" ~expect:[ body_contains "Lantern Hollow"; body_not_contains "is in the book" ])
