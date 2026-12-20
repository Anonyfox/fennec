(* The desk's write methods (web/methods/) end to end: save_article / set_draft / delete_article are
   AUTHORIZED methods — each [let%authorize] guard requires a signed-in caller (the ambient Pulse.user_id ()). We drive
   them through the reactive facade over the in-memory backend under a real Eio switch (an inline let%test
   can't boot the ambient backend). This is the "methods need userId" proof, in the app: an authenticated
   call writes, an anonymous one is DENIED before the body runs. *)

module Pulse = Fennec_pulse_app (* its module-init installs the method registrar *)

open Fennec_testing

let () =
  run ~db:":memory:" @@ fun () ->
  let draft ?(draft = false) title = { Draft.slug = ""; title; body = "# hi\n\nover **the wire**"; tags = [ "test" ]; draft } in
  let articles () = Pulse.all Article.collection in

  (* an ANONYMOUS save is refused by the guard (the ambient Pulse.user_id () = None) and writes nothing *)
  check "an anonymous save_article is refused (the guard reads the ambient Pulse.user_id ())"
    (forbidden (fun () -> call Save_article.save_article (draft "Anon")));
  check "the refused call wrote nothing" (articles () = []);

  (* an AUTHENTICATED save writes, generates the slug from the title, and stamps a publish time *)
  let slug = call ~user:"u-vera" Save_article.save_article (draft "Hello Desk") in
  check "an authed save_article returns the generated slug" (slug = "hello-desk");
  check "a published article has a published_at stamp"
    (match articles () with [ (a : Article.t) ] -> a.published_at <> "" | _ -> false);

  (* set_draft unpublishes; delete removes — both authorized *)
  check "set_draft pulled it back to draft"
    (call ~user:"u-vera" Set_draft.set_draft ("hello-desk", true) &&
     match articles () with [ (a : Article.t) ] -> a.draft && a.published_at = "" | _ -> false);
  check "delete_article removed it" (call ~user:"u-vera" Delete_article.delete_article "hello-desk" && articles () = [])
