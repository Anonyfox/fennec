(* The import wizard over HTTP, with the dirty sample sheet the app serves (public/legacy.csv): an upload
   is only KEPT, its preview judges every row (naming the column of each problem), confirm lands the ready
   ones with a flash, and undo takes them out. Only a manager; never a file over 2 MB. *)
open Fennec_hunt.Http

let legacy () = get "/legacy.csv" ~expect:[ status 200 ]; response_body ()

let upload ?(expect = [ status 302 ]) name csv =
  let t = Bb.token "/import" in
  post "/import" ~multipart:[ field "_csrf_token" t; file ~name:"sheet" ~filename:name ~content_type:"text/csv" csv ] ~expect

let%http "the import wizard" =
 fun () ->
  check "an upload is kept, not imported — and its preview judges every row" (fun () ->
      Bb.sign_in "mara";
      let csv = legacy () in
      upload "legacy.csv" csv;
      let review = header "location" in
      get review
        ~expect:[ status 200; body_contains "4 ready"; body_contains "6 refused"; body_contains "1 blank"; body_contains "not read: fax";
                  body_contains "isn't an email address"; body_contains "isn't a region on the route"; body_contains "Import 4 dens" ];
      get "/dens" ~query:[ ("owner", "all"); ("q", "Copper Hollow") ] ~expect:[ body_contains "No dens match" ]);

  check "confirm lands the ready rows; undo takes them out" (fun () ->
      Bb.sign_in "mara";
      upload "legacy.csv" (legacy ());
      let review = header "location" in
      let t = Bb.token review in
      post review ~form:[ ("_csrf_token", t); ("action", "confirm") ] ~expect:[ status 302 ];
      get review ~expect:[ body_contains "Imported 4 dens"; body_contains "Undo this import" ];
      get "/dens" ~query:[ ("owner", "all"); ("q", "Copper Hollow") ] ~expect:[ body_contains "Copper Hollow" ];
      post review ~form:[ ("_csrf_token", t); ("action", "confirm") ] ~expect:[ status 422; body_contains "already confirmed" ];
      post review ~form:[ ("_csrf_token", t); ("action", "undo") ] ~expect:[ status 302 ];
      get review ~expect:[ body_contains "Undone" ];
      get "/dens" ~query:[ ("owner", "all"); ("q", "Copper Hollow") ] ~expect:[ body_contains "No dens match" ]);

  check "an empty file, a missing file, an unknown batch" (fun () ->
      Bb.sign_in "mara";
      upload "empty.csv" "  \n" ~expect:[ status 422; body_contains "That file is empty" ];
      let t = Bb.token "/import" in
      post "/import" ~multipart:[ field "_csrf_token" t ] ~expect:[ status 422; body_contains "Choose a CSV file" ];
      get "/import/nope" ~expect:[ status 404 ]);

  check "a file over the limit is cut off before it is read" (fun () ->
      Bb.sign_in "mara";
      upload "huge.csv" (String.make (3 * 1024 * 1024) 'x') ~expect:[ status 413 ]);

  check "a rep can't post one either" (fun () ->
      Bb.sign_in "rumi";
      post "/import" ~multipart:[ field "_csrf_token" "x"; file ~name:"sheet" ~filename:"a.csv" "name,region\n" ] ~expect:[ status 403 ])
