(* The moderation loop over HTTP, both endpoints: a new den waits in the queue (invisible to the public),
   a send-back needs a reason that reaches the employer by email, an approve puts it live, a stale
   second decision is refused by the state machine (not applied twice), reports land in the queue and a
   take-down closes them — and the honeypot thanks a bot without filing anything. *)
open Hunt.Http

let manage = ref ""
let slug = ref ""

let review () = "/listings/" ^ Board.id_of !manage

(* the desk's decision form: GET the review page for its token, POST the decision to it *)
let decide ?(reason = "") decision ~expect =
  submit ~endpoint:"admin" (review ()) [ ("decision", decision); ("reason", reason) ] ~follow:true ~expect

(* the outcome the desk lands back on, in its flash: what happened, or what went wrong *)
let said msg = [ status 200; body_contains {|data-notice="done"|}; body_contains msg ]
let refused msg = [ status 200; body_contains {|data-notice="error"|}; body_contains msg ]

let%http "post → review → send back → fix → approve → live" =
 fun () ->
  check "an employer posts: pending, previewable by them, a 404 to everyone else" (fun () ->
      Board.join_employer ~email:"jobs@mirage.example" ~org:"Mirage Co";
      manage := Board.post_den "Mirage keeper";
      get !manage ~expect:[ status 200; body_contains "In review" ];
      slug := Board.slug_of !manage;
      get ("/job/" ^ !slug) ~expect:[ status 200; body_contains "data-preview"; body_contains {|name="robots" content="noindex"|} ]);
  check "the public does not see it" (fun () -> get ("/job/" ^ !slug) ~expect:[ status 404 ]);
  check "the moderator finds it in the queue; sending back needs a reason, which is emailed" (fun () ->
      Board.sign_in ~endpoint:"admin" "warden";
      get "/" ~endpoint:"admin" ~expect:[ status 200; body_contains ({|data-queue="|} ^ !slug) ];
      decide "reject" ~expect:[ status 422; body_contains "Say why" ];
      decide "reject" ~reason:"Say what the lantern costs" ~expect:(said "is now rejected");
      Board.mailed [ "jobs@mirage.example"; "needs changes"; "lantern costs" ]);
  check "the employer reads the reason, edits, resubmits" (fun () ->
      Board.sign_in "jobs@mirage.example" ~password:"dune-test-pass";
      get !manage ~expect:[ status 200; body_contains "Say what the lantern costs"; body_contains "/edit" ];
      (* the editor opens on the stored den: its salary band, its region selected *)
      get (!manage ^ "/edit")
        ~expect:[ status 200; body_contains {|value="30000"|}; body_contains {|<option value="oasis" selected|} ];
      submit (!manage ^ "/edit") (("intent", "submit") :: Board.den ~title:"Mirage keeper (lantern included)")
        ~expect:[ status_3xx ];
      get !manage ~expect:[ status 200; body_contains "In review"; body_contains "lantern included" ]);
  check "approved: live for everyone; a second approve is refused, not applied twice" (fun () ->
      Board.sign_in ~endpoint:"admin" "warden";
      decide "approve" ~expect:(said "is now live");
      get ("/job/" ^ !slug) ~expect:[ status 200; body_not_contains "data-preview"; body_contains {|"@type":"JobPosting"|} ];
      (* the button a second moderator still had on screen *)
      decide "approve" ~expect:(refused "already live");
      Board.mailed [ "jobs@mirage.example"; "is live" ]);
  check "the trail names every hand" (fun () ->
      Board.sign_in "jobs@mirage.example" ~password:"dune-test-pass";
      get !manage ~expect:[ status 200; body_contains "warden" ])

let%http "reports: the honeypot, the queue, the take-down" =
 fun () ->
  check "a bot filling the honeypot is thanked and nothing is filed" (fun () ->
      slug := Board.oasis_den ();
      submit ("/job/" ^ !slug) ~action:"?do=report"
        [ ("reason", "scam"); ("detail", "buy now"); ("website", "http://spam.example") ]
        ~expect:[ status 303; header_is "location" ("/job/" ^ !slug ^ "?reported=1") ]);
  check "the desk shows no report yet" (fun () ->
      Board.sign_in ~endpoint:"admin" "warden";
      get "/" ~endpoint:"admin" ~expect:[ status 200; body_contains {|data-reported="0"|} ]);
  check "a guest reports it; it lands in the queue" (fun () ->
      submit ("/job/" ^ !slug) ~action:"?do=report" [ ("reason", "wrong-info"); ("detail", "pay is lower"); ("website", "") ]
        ~expect:[ status 303; header_is "location" ("/job/" ^ !slug ^ "?reported=1") ];
      get ("/job/" ^ !slug ^ "?reported=1") ~expect:[ status 200; body_contains "a moderator will look at it" ]);
  check "the moderator dismisses it: the den stays up, the queue is empty; then somebody reports it again" (fun () ->
      Board.sign_in ~endpoint:"admin" "warden";
      get "/" ~endpoint:"admin";
      let row = index_of (response_body ()) ({|data-reported-den="|} ^ !slug) |> Option.get in
      let id = List.hd (all_after (String.sub (response_body ()) row (String.length (response_body ()) - row)) {|href="/listings/|}) in
      let page = "/listings/" ^ id in
      submit page ~endpoint:"admin" ~action:(page ^ "?do=dismiss") [] ~expect:[ status_3xx; header_is "location" "/" ];
      get "/" ~endpoint:"admin" ~expect:[ status 200; body_contains {|data-reported="0"|}; body_contains "the den stays up" ];
      submit ("/job/" ^ !slug) ~action:"?do=report" [ ("reason", "wrong-info"); ("detail", "pay is lower"); ("website", "") ] ~expect:[ status 303 ]);
  check "the moderator takes it down with a reason; the reports close" (fun () ->
      Board.sign_in ~endpoint:"admin" "warden";
      get "/" ~endpoint:"admin" ~expect:[ status 200; body_contains ({|data-reported-den="|} ^ !slug); body_contains "Wrong or misleading details" ];
      let row = index_of (response_body ()) ({|data-reported-den="|} ^ !slug) |> Option.get in
      let href = List.hd (all_after (String.sub (response_body ()) row (String.length (response_body ()) - row)) {|href="/listings/|}) in
      manage := "/listings/" ^ href;
      get (review ()) ~endpoint:"admin" ~expect:[ status 200; body_contains {|data-reports="1"|}; body_contains "pay is lower" ];
      decide "take-down" ~expect:[ status 422; body_contains "Say why" ];
      decide "take-down" ~reason:"Salary misstated" ~expect:(said "is now rejected");
      get "/" ~endpoint:"admin" ~expect:[ status 200; body_contains {|data-reported="0"|} ]);
  check "the den is off the board" (fun () -> get ("/job/" ^ !slug) ~expect:[ status 404 ])
