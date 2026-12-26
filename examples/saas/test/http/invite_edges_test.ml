(* What the alpha does with invites, and where they stop: the wrong account clicking a link (told so,
   with the way out), resend (a fresh link — the old one dies), withdraw (the link closes), and the
   Free plan's five seats — members plus open invites — refused in the SAME words the members page
   shows. Its own file: a fresh instance, so the seeded pack's three members leave two seats free. *)
open Hunt.Http

(* [~action]: a full pack's page has no invite form, and what the server says to a post anyway is the point *)
let post_invite ?expect pack email role =
  let members = "/p/" ^ pack ^ "/members" in
  Pb.submit members ~action:members ?expect [ ("email", email); ("role", role) ]

let invite pack email role = post_invite pack email role ~expect:[ status_3xx; header_is "location" ("/p/" ^ pack ^ "/members") ]

let state token expected = Pb.get ("/invite/" ^ token) ~expect:[ status 200; body_contains ({|data-state="|} ^ expected ^ {|"|}) ]

let%http "the wrong account, resend, withdraw, and the plan's seats" =
 fun () ->
  check "a packmate can't be invited again: the form comes back, the reason at the email field" (fun () ->
      let pack = Pb.as_alpha () in
      Pb.submit ("/p/" ^ pack ^ "/members") [ ("email", "rumi@dens.example"); ("role", "builder") ]
        ~expect:[ status 422; body_contains "re already in the pack"; body_contains {|value="rumi@dens.example"|} ]);
  check "signed in as the wrong account: told so, with the way out" (fun () ->
      let pack = Pb.as_alpha () in
      invite pack "somebody@dens.example" "builder";
      let t = Pb.invite_token "somebody@dens.example" in
      Pb.sign_in "rumi";
      Pb.get ("/invite/" ^ t) ~expect:[ status 200; body_contains {|data-state="other"|}; body_contains "somebody@dens.example"; body_contains "Sign out" ]);
  check "resend: a fresh link, the old one dead — and still one seat" (fun () ->
      let pack = Pb.as_alpha () in
      invite pack "late@dens.example" "builder";
      let first = Pb.invite_token "late@dens.example" in
      invite pack "late@dens.example" "builder";
      let second = ref first in
      eventually (fun () -> second := Pb.invite_token "late@dens.example"; if !second = first then failwith "no new link yet");
      state first "gone";
      Pb.sign_out ();
      state !second "sign-up";
      ignore (Pb.as_alpha ());
      (* 3 members + somebody + late = 5: full, though late was invited twice *)
      Pb.get ("/p/" ^ pack ^ "/members") ~expect:[ status 200; body_contains "Free packs get 5 members" ]);
  check "withdraw closes the link and frees the seat" (fun () ->
      let pack = Pb.as_alpha () in
      let t = Pb.invite_token "somebody@dens.example" in
      Pb.get ("/p/" ^ pack ^ "/members") ~expect:[ status 200 ];
      let body = response_body () in
      let key = "do=revoke&amp;invite=" in
      let rec ids from acc =
        match index_of ~from body key with
        | None -> List.sort_uniq compare acc
        | Some i -> let s = i + String.length key in let e = String.index_from body s '"' in ids e (String.sub body s (e - s) :: acc)
      in
      (* withdraw every open invite (somebody@'s and late@'s), each from its row's button *)
      List.iter
        (fun id -> Pb.submit ("/p/" ^ pack ^ "/members") ~action:("/p/" ^ pack ^ "/members?do=revoke&invite=" ^ id) [] ~expect:[ status_3xx ])
        (ids 0 []);
      state t "gone";
      Pb.get ("/p/" ^ pack ^ "/members") ~expect:[ status 200; body_contains "Send invite"; body_not_contains "Invited" ]);
  check "Free holds five seats: the sixth is refused in the plan's words, by the page and by the server" (fun () ->
      let pack = Pb.as_alpha () in
      invite pack "four@dens.example" "builder";
      invite pack "five@dens.example" "builder";
      Pb.get ("/p/" ^ pack ^ "/members") ~expect:[ status 200; body_contains "Free packs get 5 members"; body_not_contains "Send invite" ];
      (* the form is gone; posting it anyway gets the same words from the server *)
      post_invite pack "six@dens.example" "builder" ~expect:[ status 422; body_contains "Free packs get 5 members" ])
