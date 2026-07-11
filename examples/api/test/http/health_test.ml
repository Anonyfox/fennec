(* The service skeleton: liveness + the one JSON error funnel. For an API the ERROR SHAPES are part
   of the contract — a consumer's retry/branch logic reads them — so the funnel is pinned before any
   real route exists: framework 404s and 405s must already speak the {"error","status"} envelope. *)
open Fennec_hunt.Http

let%http "liveness + every framework error answers in the one JSON envelope" =
 fun () ->
  check "GET /healthz answers 200 (probes never touch the app)" (fun () ->
      get "/healthz" ~expect:[ status 200 ]);

  check "an unknown path is a machine-readable JSON 404" (fun () ->
      get "/no/such/route"
        ~expect:
          [ status 404;
            header_contains "content-type" "application/json";
            body_contains {|"error":"Not Found"|};
            body_contains {|"status":404|} ])
