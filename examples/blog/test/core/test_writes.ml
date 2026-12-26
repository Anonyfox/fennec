(* What the desk does, as its browser asks for it: each method is for who is signed in, and what an anonymous caller asks for is refused before
   anything is written. The same with what is seen: a draft is the desk's alone. *)

module Pulse = Fennec.Pulse

open Fennec_testing

let () =
  run ~db:":memory:" @@ fun () ->
  let draft ?(draft = false) title = { Draft.slug = ""; title; body = "# hi\n\nover **the wire**"; tags = [ "test" ]; draft } in
  let articles () = Pulse.all Article.collection in

  check "an anonymous save is refused"
    (forbidden (fun () -> call (fun () -> Save_article.call ~draft:(draft "Anon"))));
  check "the refused call wrote nothing" (articles () = []);

  let vera = match Fennec.Accounts.(create_user (current ()) ~username:"vera" ~password:"open-sesame" ()) with Ok u -> u.id | Error _ -> assert false in
  let save it = call ~user:vera (fun () -> Save_article.call ~draft:it) in
  let slug = save (draft "Hello Desk") in
  check "an author's save returns the slug, made of the title" (slug = "hello-desk");
  check "a published article has its date, and its author's name"
    (match articles () with [ (a : Article.t) ] -> a.published_at <> "" && a.author = "vera" | _ -> false);

  check "a second one of the same title has a slug of its own" (save (draft ~draft:true "Hello Desk") = "hello-desk-2");
  check "the magazine has what is published, and the desk all of it"
    (List.length (sees (fun () -> Published.live ())) = 1 && List.length (sees ~user:vera (fun () -> All_articles.live ())) = 2
    && forbidden (fun () -> sees (fun () -> All_articles.live ())));
  call ~user:vera (fun () -> Delete_article.call ~slug:"hello-desk-2");

  call ~user:vera (fun () -> Set_draft.call ~slug:"hello-desk" ~draft:true);
  check "it is taken back, and has no date"
    (match articles () with [ (a : Article.t) ] -> a.draft && a.published_at = "" | _ -> false);
  call ~user:vera (fun () -> Delete_article.call ~slug:"hello-desk");
  check "it is deleted" (articles () = [])
