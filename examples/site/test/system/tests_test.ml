(* The tests that `fennec dev` runs after an edit: they keep nothing waiting, and none is forgotten. *)

module E2e = Fennec_e2e.Make (Hunt)
module S = Hunt.System
open Yojson.Safe.Util

let%system "a test that never ends silences nothing, and a file's first test runs with the edit that adds it" = fun sb ->
  let app file = Filename.concat (E2e.app_dir ()) file in
  let dev = E2e.dev sb in
  E2e.ready dev;
  let seen = ref 0 in
  (* the next verdict that says all of this *)
  let told what =
    let says event = List.for_all (S.contains (to_string (member "summary" event))) what in
    S.wait_until ~timeout:60. (fun () -> List.exists says (List.filteri (fun i _ -> i >= !seen) (E2e.told ())));
    seen := List.length (E2e.told ())
  in
  S.with_edit sb (app "web/components/marketing/site_card.mlx")
    (fun code -> code ^ "\nlet%test \"goes on and on\" = while true do ignore (Sys.opaque_identity 1) done; true\n")
    (fun () -> S.wait_output dev ~timeout:60. "site_card.mlx" (* the page has it, and its tests begin *));
  told [ "site_card.mlx changed"; "backend restart"; " 0 failed" ];
  S.with_edit sb (app "collections/ticket.ml")
    (fun code -> code ^ "\nlet%test \"the first of its file\" = false\n")
    (fun () -> told [ "1 failed"; "the first of its file" ]);
  told [ " 0 failed" ]
