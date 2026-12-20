(* The pure rules both sides run — the browser filters a rep's table with them, the server re-runs them for
   a bulk action and an export, so one answer is the only answer: the URL grammar of a view (view.ml), the
   note formatting (mdlite.ml), the regions (region.ml), the dates (stamp.ml), the pipeline (deal.ml). *)

let check msg c = if c then Printf.printf "  ok: %s\n%!" msg else (Printf.printf "  FAIL: %s\n%!" msg; exit 1)

let den ?(region = "North Rim") ?(size = Den.Burrow) ?(tags = []) ?(owner = "u-rumi") ?(handle = "rumi") ?(updated = 0.) name : Den.t =
  { id = "d-" ^ name; name; region; size; tags; phone = ""; owner; owner_handle = handle; batch = ""; created_at = 0.;
    updated_at = updated }

let names = List.map (fun (d : Den.t) -> d.name)

let () =
  print_endline "the URL grammar of a table view";
  let v = View.of_query [ ("q", " lamps "); ("region", "red-canyon"); ("owner", "all"); ("sort", "-updated"); ("page", "3") ] in
  check "a query reads into a view (trimmed; a leading - is descending)"
    (v = { View.q = "lamps"; region = "red-canyon"; stage = ""; owner = "all"; sort = "updated"; dir = Desc; page = 3 });
  check "and writes back to the same canonical query" (View.to_query v = "q=lamps&region=red-canyon&owner=all&sort=-updated&page=3");
  check "a view round-trips through its URL" (View.of_query (Paw.Http.parse_query (View.to_query v)) = v);
  check "values are percent-encoded" (View.to_query { View.empty with q = "rope & pitons" } = "q=rope%20%26%20pitons");
  check "the empty view is the bare path" (View.href "/dens" View.empty = "/dens");
  check "page 1 is never written; a junk page is page 1"
    (View.to_query { View.empty with page = 1 } = "" && (View.of_query [ ("page", "x") ]).page = 1 && (View.of_query [ ("page", "0") ]).page = 1);
  check "what a bulk action matches is the view on every page" (View.matching v = "q=lamps&region=red-canyon&owner=all&sort=-updated");
  check "a heading click sorts by it, a second click flips it, both back to page 1"
    (let a = View.sorted_by "name" { v with page = 4 } in
     let b = View.sorted_by "name" a in
     a.sort = "name" && a.dir = Asc && a.page = 1 && b.dir = Desc && b.page = 1);

  print_endline "whose rows, and which";
  let book =
    [ den "Den of Thorns" ~tags:[ "rope"; "lamps" ] ~updated:3.; den "Rust Arch" ~region:"Red Canyon" ~size:Den.Warren ~tags:[ "rope" ] ~updated:1.;
      den "Salt Cellar" ~region:"Salt Flats" ~size:Den.Colony ~owner:"u-kit" ~handle:"kit" ~updated:2. ]
  in
  let rows ?(me = "u-rumi") ?(default = "me") v = names (View.Dens.all ~me ~default v book) in
  check "an empty owner means the person's own patch" (rows View.empty = [ "Den of Thorns"; "Rust Arch" ]);
  check "…or, for a viewer (default all), the whole book" (rows ~me:"u-ash" ~default:"all" View.empty = [ "Den of Thorns"; "Rust Arch"; "Salt Cellar" ]);
  check "owner=all and owner=<id> say whose" (rows { View.empty with owner = "all" } |> List.length = 3 && rows { View.empty with owner = "u-kit" } = [ "Salt Cellar" ]);
  check "search reads name, region, owner and tags, any case"
    (rows { View.empty with q = "LAMPS" } = [ "Den of Thorns" ] && rows { View.empty with q = "canyon"; owner = "all" } = [ "Rust Arch" ]
     && rows { View.empty with q = "kit"; owner = "all" } = [ "Salt Cellar" ]);
  check "the region filter is the region's slug" (rows { View.empty with region = "red-canyon" } = [ "Rust Arch" ]);
  check "sorting: by size rank, by last update, descending"
    (rows { View.empty with owner = "all"; sort = "size"; dir = Desc } = [ "Salt Cellar"; "Rust Arch"; "Den of Thorns" ]
     && rows { View.empty with owner = "all"; sort = "updated" } = [ "Rust Arch"; "Salt Cellar"; "Den of Thorns" ]);
  print_endline "the people, beside their dens";
  let at_den = Hashtbl.create 4 in
  List.iter (fun (d : Den.t) -> Hashtbl.replace at_den d.id d) book;
  let fox ?(title = "") den name : Fox.t =
    let d = Hashtbl.find at_den ("d-" ^ den) in
    { id = "f-" ^ name; den = d.id; name; email = ""; title; owner = d.owner; batch = ""; created_at = 0. }
  in
  let people =
    [ fox "Den of Thorns" "Iska" ~title:"Quartermaster"; fox "Rust Arch" "Pell" ~title:"Buyer"; fox "Salt Cellar" "Tamsin" ~title:"Owner" ]
  in
  let folk ?(me = "u-rumi") v =
    List.map (fun (f : Fox.t) -> f.name) (View.Foxes.all ~me ~default:"me" ~den_of:(Hashtbl.find_opt at_den) v people)
  in
  check "a rep's people are their patch's" (folk View.empty = [ "Iska"; "Pell" ]);
  check "search reads the person AND their den" (folk { View.empty with q = "thorns" } = [ "Iska" ] && folk { View.empty with q = "buyer" } = [ "Pell" ]);
  check "the region filter is the den's" (folk { View.empty with owner = "all"; region = "salt-flats" } = [ "Tamsin" ]);
  check "sorting by the den's name" (folk { View.empty with owner = "all"; sort = "den"; dir = Desc } = [ "Tamsin"; "Pell"; "Iska" ]);
  let many = List.init 60 (fun i -> Printf.sprintf "den %02d" i) in
  let w = View.window { View.empty with page = 3 } many in
  check "a window is a page of 25, and knows the whole" (w.total = 60 && w.pages = 3 && w.page = 3 && List.length w.rows = 10 && List.hd w.rows = "den 50");
  check "a page past the end is the last page" ((View.window { View.empty with page = 9 } many).page = 3);
  check "nothing is one empty page" (let e = View.window View.empty [] in e.pages = 1 && e.rows = [] && e.total = 0);

  print_endline "notes";
  check "bold, emphasis, code, links — as spans, never markup"
    (Mdlite.parse "**Iska** wants *winter* oil, `12%` off: https://x.example/c"
     = [ Mdlite.Para [ [ Bold "Iska"; Text " wants "; Em "winter"; Text " oil, "; Code "12%"; Text " off: "; Link "https://x.example/c" ] ] ]);
  check "dash lines are a list" (Mdlite.parse "- 40 casks\n- before frost" = [ Mdlite.Bullets [ [ Text "40 casks" ]; [ Text "before frost" ] ] ]);
  check "what looks like HTML stays text" (Mdlite.parse "<b>hi</b>" = [ Mdlite.Para [ [ Text "<b>hi</b>" ] ] ]);
  check "an unclosed marker is just a character" (Mdlite.parse "2 * 3" = [ Mdlite.Para [ [ Text "2 * 3" ] ] ]);
  check "plain text drops the formatting" (Mdlite.plain "**Iska** and *oil*\n- casks" = "Iska and oil casks");

  print_endline "regions, dates, the pipeline";
  check "a region is matched whatever its case and spacing" (Region.canonical "  red canyon " = Some "Red Canyon" && Region.canonical "Moon Basin" = None);
  check "every region round-trips through its slug" (List.for_all (fun r -> Region.of_slug (Region.slug r) = Some r) Region.all);
  let t = 1797746400. (* 2026-12-20 06:00 UTC, a Sunday *) in
  check "the civil date" (Stamp.civil t = (2026, 12, 20) && Stamp.day t = "2026-12-20" && Stamp.civil 0. = (1970, 1, 1));
  check "the short stamp" (Stamp.short t = "Dec 20, 06:00");
  check "weekdays count from Monday" (Stamp.weekday t = 6 && Stamp.weekday 0. = 3);
  check "how long ago, in whole days" (Stamp.ago ~now:t t = "today" && Stamp.ago ~now:t (t -. 86_400.) = "yesterday" && Stamp.ago ~now:t (t -. (5. *. 86_400.)) = "5 days ago");
  check "coins read with thousands" (Deal.coins 72543 = "72,543" && Deal.coins 400 = "400");
  check "the pipeline's order, and which stages are still open"
    (List.map Deal.stage_slug Deal.stages = [ "sniffing"; "visited"; "offer"; "won"; "lost" ]
     && List.filter Deal.is_open Deal.stages = [ Deal.Sniffing; Visited; Offer ]
     && List.for_all (fun s -> Deal.stage_of_slug (Deal.stage_slug s) = Some s) Deal.stages);
  print_endline "all rules hold"
