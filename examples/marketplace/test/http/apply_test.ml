(* Applying with a CV, and who may read it back. The CV is the most sensitive thing the board holds, so
   every door is tried: a lying file is refused (extension, declared type AND bytes must agree), a huge
   upload is cut off before it is parsed, the den's employer downloads it as an attachment nobody caches,
   any other employer gets a 404, a seeker a 403. *)
open Fennec_hunt.Http

let file ?(content_type = "application/pdf") name data = Fennec_hunt.Http.file ~name:"cv" ~filename:name ~content_type data
let fields = [ ("name", "Rumi"); ("email", "rumi@dunes.example"); ("note", "Six seasons at the west well.") ]

(* the den rumi applied to, and the application's CV id — threaded from check to check *)
let den = ref ""
let cv = ref ""

let%http "a seeker applies with a CV; only the den's employer reads it" =
 fun () ->
  check "lying, missing and huge CVs are refused; a real one goes in" (fun () ->
      den := Board.oasis_den ();
      let page = "/apply/" ^ !den in
      Board.sign_in "rumi";
      get page ~expect:[ status 200; body_contains {|enctype="multipart/form-data"|}; body_contains {|value="rumi@dunes.example"|} ];
      Board.submit page fields ~files:[ file "cv.pdf" "MZ\x90\x00 this is an exe" ] ~expect:[ status 422; body_contains "isn't really a PDF" ];
      Board.submit page fields ~files:[ file ~content_type:"application/msword" "cv.doc" "words" ] ~expect:[ status 422; body_contains "PDF or a .txt" ];
      Board.submit page fields ~expect:[ status 422; body_contains "Attach your CV" ];
      Board.submit page fields ~files:[ file "cv.pdf" ("%PDF-1.7\n" ^ String.make (3 * 1024 * 1024) 'x') ] ~expect:[ status 413 ];
      Board.submit page fields ~files:[ file "C:\\Users\\rumi\\cv.pdf" Board.pdf ]
        ~expect:[ status 302; header_is "location" ("/job/" ^ !den ^ "?applied=1") ];
      get ("/job/" ^ !den ^ "?applied=1") ~expect:[ status 200; body_contains "Your application is in"; body_contains "You applied on" ];
      Board.submit page fields ~files:[ file "cv.pdf" Board.pdf ] ~expect:[ status 302; header_is "location" ("/job/" ^ !den ^ "?applied=1") ];
      get "/applications" ~expect:[ status 200; body_contains ("/job/" ^ !den) ];
      Board.mailed [ "hiring@oasis-works.example"; "New application" ]);
  check "the den's employer sees the application and downloads the CV" (fun () ->
      Board.sign_in "oasis";
      get "/dashboard" ~expect:[ status 200 ];
      let manage = List.find (fun p -> get ("/listings/" ^ p) ~expect:[ status 200 ]; Board.index_of (response_body ()) ("/job/" ^ !den) <> None)
          (Board.all_after (response_body ()) {|href="/listings/|}) in
      get ("/listings/" ^ manage) ~expect:[ status 200; body_contains {|data-apps="1"|}; body_contains "cv.pdf"; body_contains "Six seasons" ];
      cv := List.hd (Board.all_after (response_body ()) {|href="/cv/|});
      get ("/cv/" ^ !cv)
        ~expect:[ status 200; body_is Board.pdf; content_type "application/pdf"; header_contains "content-disposition" {|attachment; filename="cv.pdf"|};
                  header_contains "cache-control" "no-store" ]);
  check "another employer gets a 404, the seeker a 403, a guest the sign-in" (fun () ->
      get ("/cv/" ^ !cv) ~expect:[ status 302; header_contains "location" "/login?next=" ];
      Board.join_employer ~email:"jobs@mirage.example" ~org:"Mirage Co";
      get ("/cv/" ^ !cv) ~expect:[ status 404 ];
      get "/cv/000000000000000000000000" ~expect:[ status 404 ];
      Board.sign_in "rumi";
      get ("/cv/" ^ !cv) ~expect:[ status 403 ])

let%http "a den not taking applications says so" =
 fun () ->
  check "an unknown den" (fun () ->
      Board.sign_in "rumi";
      get "/apply/no-such-den" ~expect:[ status 200; body_contains "isn't taking applications" ])
