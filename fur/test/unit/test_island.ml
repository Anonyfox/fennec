open Fur

let text_json = { Json.write = Printf.sprintf "%S"; read = (fun s -> try Ok (Scanf.sscanf s "%S" Fun.id) with _ -> Error "no text") }

(* islands: the server half — the marker, its props, the per-render flag, the document slot *)
let%test "Island.render: the SSR'd view inside a marker carrying the name + the props JSON" =
  let island_ = Island.v "web/components/greeter.mlx" text_json (fun who () () -> h "b" [] [ text ("hi " ^ who) ]) in
  let html = Data.with_context (fun () -> to_html (Island.render island_ "ana")) in
  Hunt_unit.contains html {|<fur-island data-island="greeter" data-props="&quot;ana&quot;"|}
  && Hunt_unit.contains html "<b>hi ana</b></fur-island>"

let%test "Island: the props round-trip through the codec (what the browser decodes)" =
  let island_ = Island.v "web/components/greeter.mlx" text_json (fun _ () () -> text "") in
  Island.decode island_ ("\"bo\"") = Ok "bo" && Island.name island_ = "greeter"

let%test "Island.used is per render: set by a render, fresh in the next context" =
  let island_ = Island.plain "x.mlx" (fun () () -> text "") in
  let used_after_render = Data.with_context (fun () -> ignore (to_html (Island.render island_ ())); Island.used ()) in
  let fresh = Data.with_context (fun () -> Island.used ()) in
  used_after_render && not fresh

let%test "a page boots its bundle; one that is still boots nothing, or the islands that are on it" =
  let island = Island.plain "x.mlx" (fun () () -> text "") in
  let scripts ?script view =
    Data.with_context @@ fun () ->
    let body = to_html (view ()) in
    Data.put_seed "k" "v";
    to_html (Doc.scripts (Doc.around ?script body))
  in
  let boots script = {|<script>window.__FUR_DATA__={"k":"v"}</script><script src="|} ^ script ^ {|" defer></script>|} in
  scripts (fun () -> text "") = ""
  && scripts (Island.render island) = boots "/_apps/fur_islands/main.js"
  && scripts ~script:"/_apps/den/main.js" (Island.render island) = boots "/_apps/den/main.js"
