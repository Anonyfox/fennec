open Fur

let%test_unit "title last wins" =
  let r = Head.resolve [ (0, [Head.Tag.title "A"; Head.Tag.meta ~name:"description" "old"]);
                          (1, [Head.Tag.title "B"; Head.Tag.meta ~name:"description" "new"; Head.Tag.meta ~property:"og:x" "y"]) ] in
  Hunt_unit.check "title last wins"
    (List.exists (function Head.Title "B" -> true | _ -> false) r)

let%test_unit "stale title dropped" =
  let r = Head.resolve [ (0, [Head.Tag.title "A"]); (1, [Head.Tag.title "B"]) ] in
  Hunt_unit.check "stale title dropped"
    (not (List.exists (function Head.Title "A" -> true | _ -> false) r))

let%test_unit "meta deduped by name (last)" =
  let r = Head.resolve [ (0, [Head.Tag.meta ~name:"description" "old"]);
                          (1, [Head.Tag.meta ~name:"description" "new"]) ] in
  Hunt_unit.check "meta deduped by name (last)"
    (List.exists (function Head.Meta a -> List.assoc_opt "content" a = Some "new" | _ -> false) r)

let%test_unit "non-conflicting kept" =
  let r = Head.resolve [ (0, [Head.Tag.title "A"]);
                          (1, [Head.Tag.meta ~property:"og:x" "y"]) ] in
  Hunt_unit.check "non-conflicting kept"
    (List.exists (function Head.Meta a -> List.assoc_opt "property" a = Some "og:x" | _ -> false) r)

let%test "alternates sharing a URL stay distinct by hreflang; a link re-registered still dedupes" =
  let alt l = Head.Tag.link ~rel:"alternate" ~attrs:[ ("hreflang", l) ] "https://x.example/en/about" in
  let r = Head.resolve [ (0, [ alt "en"; alt "x-default"; alt "de" ]); (1, [ alt "en" ]) ] in
  List.length r = 3
  && Head.tag_key (Head.Tag.link ~rel:"canonical" "/a") = "link:canonical:/a"

let%test_unit "tag_key title" =
  Hunt_unit.check_eq "tag_key title"
    ~expected:"title" ~got:(Head.tag_key (Head.Tag.title "z"))

(* pinned: these exact keys are what the SSR head carries and the browser recomputes (the jsoo side
   was checked against node once; a change here is a change to every rendered page's data-fh) *)
let%test "head fingerprints are pinned (a change re-keys every rendered head)" =
  Head.tag_key (Head.Tag.json_ld {|{"@type":"Thing"}|}) = "jsonld:" ^ Head.fingerprint {|{"@type":"Thing"}|}
  && String.length (Head.fingerprint "x") = 16
  && Head.fingerprint "<script>a</script>" <> Head.fingerprint "<script>b</script>"

let%test "structured data never ends its <script>, and says the same" =
  Head.Tag.json_ld {|{"name":"Say \"hi\" </script><b>","n":3}|} = Head.Json_ld {|{"name":"Say \"hi\" \u003c/script>\u003cb>","n":3}|}

let%test_unit "tag_key meta" =
  Hunt_unit.check_eq "tag_key meta"
    ~expected:"meta:description" ~got:(Head.tag_key (Head.Tag.meta ~name:"description" "z"))

(* per-request Head isolation: each render context (a [Data.with_context] binding — fiber-local
   on the concurrent server, the reset fallback outside Eio) gets its OWN Head registry, so one render's
   <title>/meta can never leak into the next. Unit-level proof of the server fix; the http suite proves
   it end-to-end (a no-title /hello after a titled /). *)
let%test "Head registry is per-context — tags do not leak across renders" =
  let sub h n =
    let nh = String.length h and nn = String.length n in
    let rec go i = i + nn <= nh && (String.sub h i nn = n || go (i + 1)) in
    nn = 0 || go 0
  in
  let h1 = Data.with_context (fun () -> Head.title "Page A"; Head.to_ssr ()) in
  let h2 = Data.with_context (fun () -> Head.title "Page B"; Head.to_ssr ()) in
  let h3 = Data.with_context (fun () -> Head.to_ssr ()) in
  sub h1 "Page A"
  && (not (sub h1 "Page B"))
  && sub h2 "Page B"
  && (not (sub h2 "Page A"))  (* B's render must not see A's title *)
  && (not (sub h3 "Page A"))
  && (not (sub h3 "Page B"))  (* a no-title render is empty — the exact /hello leak, guarded *)

let%test "Head.lang: the page's language reaches <html lang> (Doc.lang), last one wins, never a <head> tag" =
  let contains h n =
    let nh = String.length h and nn = String.length n in
    let rec go i = i + nn <= nh && (String.sub h i nn = n || go (i + 1)) in
    go 0
  in
  let declared, head, ctx_lang =
    Data.with_context (fun () ->
        Head.lang "en";
        Head.title "Over ons";
        Head.lang "nl";
        let ctx = Doc.around "" in
        (Head.resolved_lang (), Head.to_ssr (), Doc.lang ctx))
  in
  let undeclared = Data.with_context (fun () -> Head.resolved_lang ()) in
  declared = Some "nl" && ctx_lang = "nl" && (not (contains head "lang")) && contains head "Over ons"
  && undeclared = None
  && Data.with_context (fun () -> Doc.lang ~default:"de" (Doc.around "")) = "de"
