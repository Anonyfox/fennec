(* The tests that `fennec dev` runs after an edit: they keep nothing waiting, and none is forgotten. *)

module E2e = Fennec_e2e.Make (Hunt)
module S = Hunt.System
open Yojson.Safe.Util

let events sb =
  S.read sb "agent/events.jsonl" |> String.split_on_char '\n'
  |> List.filter_map (fun line -> match Yojson.Safe.from_string line with event -> Some event | exception Yojson.Json_error _ -> None)

let replaced ~by what text = Str.replace_first (Str.regexp_string what) by text

let%system "a test that never ends silences nothing, and a library's first tests run with the edit that adds them" = fun sb ->
  let app file = Filename.concat (E2e.app_dir ()) file in
  let dev = E2e.dev sb ~args:[ "--agent-dir=" ^ Filename.concat (S.dir sb) "agent" ] in
  E2e.ready dev;
  let seen = ref 0 in
  (* the next verdict that says all of this *)
  let told what =
    let says event = List.for_all (S.contains (to_string (member "summary" event))) what in
    S.wait_until ~timeout:60. (fun () -> List.exists says (List.filteri (fun i _ -> i >= !seen) (events sb)));
    seen := List.length (events sb)
  in
  S.with_edit sb (app "web/components/marketing/site_card.mlx")
    (fun code -> code ^ "\nlet%test \"goes on and on\" = while true do ignore (Sys.opaque_identity 1) done; true\n")
    (fun () -> S.wait_output dev ~timeout:60. "site_card.mlx" (* the page has it, and its tests begin *));
  told [ "site_card.mlx changed"; "backend restart"; " 0 failed"; "· warm" ];
  S.with_edit sb (app "collections/dune")
    (fun stanza -> replaced "(preprocess\n  (pps fennec.pulse.sift.ppx)" ~by:"(inline_tests)\n (preprocess\n  (pps fennec.pulse.sift.ppx hunt.ppx)" stanza)
    (fun () -> S.with_edit sb (app "collections/ticket.ml") (fun code -> code ^ "\nlet%test \"the first of its library\" = false\n") (fun () -> told [ "1 failed"; "the first of its library" ]));
  told [ " 0 failed" ]
