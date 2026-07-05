(* The desk's write methods (web/methods/) end to end: save_article / set_draft / delete_article are
   AUTHORIZED methods — each [let%authorize] guard requires a signed-in caller (the ambient Pulse.user_id ()). We drive
   them through the reactive facade over the in-memory backend under a real Eio switch (an inline let%test
   can't boot the ambient backend). This is the "methods need userId" proof, in the app: an authenticated
   call writes, an anonymous one is DENIED before the body runs. *)

let () = Unix.putenv "MONGO_URL" ":memory:"

module Pulse = Fennec_pulse_app (* its module-init installs the method registrar *)
module R = Fennec_pulse_app.R
module B = Bson

let check msg c = if c then Printf.printf "  ok: %s\n%!" msg else (Printf.printf "  FAIL: %s\n%!" msg; exit 1)

let () =
  (* referencing each method forces its module-init, which registers the server handler *)
  ignore Save_article.save_article;
  ignore Set_draft.set_draft;
  ignore Delete_article.delete_article;
  Eio_main.run @@ fun _env ->
  Eio.Switch.run @@ fun sw ->
  Fennec_mongo_dynamic.Dynamic.set_switch sw;

  let payload ?(draft = false) (title : string) : Bson.t =
    Sift.to_bson Draft.codec { Draft.slug = ""; title; body = "# hi\n\nover **the wire**"; tags = [ "test" ]; draft }
  in
  let apply ?(user_id = None) name args = R.apply ~user_id ~remote_ip:None ~set_user_id:(fun _ -> ()) name args in

  (* an ANONYMOUS save is denied by the guard (the ambient Pulse.user_id () = None) and writes nothing *)
  let denied = try ignore (apply "save_article" [ payload "Anon" ]); false with _ -> true in
  check "an anonymous save_article is DENIED (the guard reads the ambient Pulse.user_id ())" denied;
  check "the denied call wrote nothing" (Pulse.all Article.collection = []);

  (* an AUTHENTICATED save writes, generates the slug from the title, and stamps a publish time *)
  let slug = apply ~user_id:(Some "u-vera") "save_article" [ payload "Hello Desk" ] in
  check "an authed save_article returns the generated slug" (slug = B.String "hello-desk");
  check "the article is now in the collection" (List.length (Pulse.all Article.collection) = 1);
  check "a published article has a published_at stamp"
    (match Pulse.all Article.collection with [ (a : Article.t) ] -> a.published_at <> "" | _ -> false);

  (* set_draft unpublishes; delete removes — both authorized *)
  ignore (apply ~user_id:(Some "u-vera") "set_draft" [ B.String "hello-desk"; B.Bool true ]);
  check "set_draft pulled it back to draft"
    (match Pulse.all Article.collection with [ (a : Article.t) ] -> a.draft && a.published_at = "" | _ -> false);
  ignore (apply ~user_id:(Some "u-vera") "delete_article" [ B.String "hello-desk" ]);
  check "delete_article removed it" (Pulse.all Article.collection = []);

  Printf.printf "all write-method tests passed\n%!"
