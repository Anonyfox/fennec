(* `fennec agent selftest`: every adapter wraps a verdict so that it is still there, in a JSON object. No dev server, no harness, no settings touched. *)

let probe (harness : Harness.t) =
  let said = harness.render_feedback ~event:"PostToolUse" ~text:"selftest verdict" in
  (harness.id, Harness.contains said "selftest verdict" && String.starts_with ~prefix:"{" said && String.ends_with ~suffix:"}" said)

let run () = List.map probe Registry.all

let%test "selftest passes for every registered adapter" = List.for_all snd (run ())
