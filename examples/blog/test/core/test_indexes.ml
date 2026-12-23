(* What the article's indexes are for: a slug is the address of one article for good, and the feed is read in order without
   reading every article. *)

open Fennec_testing

let article slug =
  { Article.id = ""; slug; title = "Hello"; body = ""; tags = []; author = "vera"; hero = ""; published_at = "2026-12-01 08:00:00";
    draft = false }

let () =
  run @@ fun () ->
  ignore (Article.create (article "hello-desk"));
  check "a slug is taken once" (raises (fun () -> Article.create (article "hello-desk")) <> None);
  check "an article is found by its slug without reading them all"
    (scans (fun () -> Article.find_one Article.([%q slug = "hello-desk"])) = [])
