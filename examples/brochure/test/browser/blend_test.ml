(* The Blend Builder island in a REAL browser — the one interactive piece of the brochure. It proves the
   whole islands loop: the static page SSRs the island at its initial state inside its marker, the islands
   bundle (no app bundle exists) hydrates just that marker (window.__fur_hydrated), and nudging a dial
   re-runs the pure [recommend] over the three signals so the named blend recomputes live — no round-trip.
   The dials carry a [data-dial] marker for a stable selector. *)
open Hunt.Browser
module E2e = Fennec_e2e.Make (Hunt)


let%browser "the Blend Builder hydrates and recomputes the blend reactively" = fun page ->
  page
  |> goto "/"
  (* SSR: every dial starts at 3, so the balanced House blend is the server-rendered result *)
  |> expect_text ".blend-result" "Sandpaw House — balanced, our daily pour."
  |> E2e.hydrated
  (* nudge Acidity 3 -> 4: [recommend] now picks Morning Mirage, live, with no page load *)
  |> click {|[data-dial="acidity"] .dial-btn:last-child|}
  |> expect_text ".dial[data-dial=\"acidity\"] .dial-value" "4"
  |> expect_text ".blend-result" "Morning Mirage — bright, citrusy, wide awake."
  |> ignore

let%browser "the dials clamp at their bounds (a dark, full-bodied pour is Dune Dust)" = fun page ->
  page
  |> goto "/"
  |> E2e.hydrated
  (* push Body and Roast up to 4 each — the bold, dark corner of the space *)
  |> click {|[data-dial="body"] .dial-btn:last-child|}
  |> click {|[data-dial="roast"] .dial-btn:last-child|}
  |> expect_text ".blend-result" "Dune Dust — dark, bold, and unafraid."
  |> ignore
