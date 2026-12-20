(* THE INVITE LINK — the flow every SaaS fumbles, for all three people who click it: someone brand new
   (signs up, joined on creation), someone with an account (signs in, comes straight back, joins), and
   someone signed in as the wrong account (told so — invite_edges_test.ml, with what the alpha does to
   invites and the plan's seat limit: those need a fresh pack's seats). The invite email itself is read
   from the dev mailbox. *)
open Fennec_hunt.Http

let invite pack email role =
  Pb.submit ("/p/" ^ pack ^ "/members") [ ("email", email); ("role", role) ]
    ~expect:[ status 302; header_is "location" ("/p/" ^ pack ^ "/members") ]

let state token expected = Pb.get ("/invite/" ^ token) ~expect:[ status 200; body_contains ({|data-state="|} ^ expected ^ {|"|}) ]

let%http "someone brand new signs up from the link and lands in the pack" =
 fun () ->
  let token = ref "" and pack = ref "" in
  check "the alpha invites a new address; the mail carries the link" (fun () ->
      pack := Pb.as_alpha ();
      let pack = !pack in
      invite pack "fennek@dens.example" "builder";
      token := Pb.invite_token "fennek@dens.example";
      Pb.get ("/p/" ^ pack ^ "/members") ~expect:[ body_contains "fennek@dens.example"; body_contains "Withdraw" ]);
  check "a guest is offered signup; signing up joins the pack" (fun () ->
      let pack = !pack in
      state !token "sign-up";
      Pb.get ("/signup?invite=" ^ !token) ~expect:[ status 200; body_contains "Join your pack"; body_contains {|value="fennek@dens.example"|} ];
      Pb.sign_up ~invite:!token ~handle:"fennek" ~email:"fennek@dens.example" ();
      if header "location" <> "/p/" ^ pack then failwith ("landed on " ^ header "location");
      Pb.get ("/p/" ^ pack ^ "/members") ~expect:[ status 200; body_contains "fennek" ];
      (* clicking the used link again, as a member, just opens the pack *)
      state !token "member");
  check "the used link is closed to anyone else" (fun () -> state !token "gone")

let%http "someone with an account signs in and comes straight back" =
 fun () ->
  let token = ref "" in
  check "the alpha invites vex (who runs another pack)" (fun () ->
      let pack = Pb.as_alpha () in
      invite pack "vex@dens.example" "scout";
      token := Pb.invite_token "vex@dens.example");
  check "signed out: sign in, back to the link, join" (fun () ->
      let pack = Pb.crew () in
      state !token "sign-in";
      let back = "/invite/" ^ !token in
      Pb.get back ~expect:[ body_contains ("/login?next=" ^ url_encode back) ];
      Pb.sign_in ~next:back "vex";
      if header "location" <> back then failwith ("sign-in went to " ^ header "location");
      state !token "join";
      Pb.submit back [ ("accept", "yes") ] ~expect:[ status 302; header_is "location" ("/p/" ^ pack) ];
      Pb.get ("/p/" ^ pack ^ "/members") ~expect:[ status 200; body_contains "vex" ];
      (* vex is a scout here — and still the alpha of their own pack *)
      Pb.get ("/p/" ^ pack ^ "/settings") ~expect:[ status 403 ])

