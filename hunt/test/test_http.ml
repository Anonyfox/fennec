(* The env-contract drift guard: the suite-side names (hunt: Test_proto) and the CLI-side mirrors
   (framework: Paw.Dev_proto) must agree — for the target URL and for the endpoint map. This is the
   ONE test in hunt that cross-links fennec-paw — all other Http assertions are inline in http.ml. *)

let () =
  let tp = Fennec_hunt.Test_proto.env_url in
  let dp = Paw.Dev_proto.env_test_url in
  if tp = dp then Printf.printf "  ok   env contract mirror agrees (Test_proto = Dev_proto)\n"
  else (Printf.printf "  FAIL env contract: Test_proto.env_url=%S ≠ Dev_proto.env_test_url=%S\n" tp dp; exit 1)

let () =
  let tp = Fennec_hunt.Test_proto.env_endpoints in
  let dp = Paw.Dev_proto.env_test_endpoints in
  if tp = dp then Printf.printf "  ok   endpoints mirror agrees (Test_proto = Dev_proto)\n"
  else (Printf.printf "  FAIL endpoints contract: Test_proto.env_endpoints=%S ≠ Dev_proto.env_test_endpoints=%S\n" tp dp; exit 1)

(* the payload codec must round-trip across the two packages (encode: paw; decode: hunt) *)
let () =
  let named = [ ("web", "http://localhost:8201"); ("desk", "http://localhost:8202") ] in
  if Fennec_hunt.Test_proto.parse_endpoints (Paw.Dev_proto.encode_endpoints named) = named then
    Printf.printf "  ok   endpoint payload round-trips across the packages\n"
  else (Printf.printf "  FAIL endpoint payload does not round-trip\n"; exit 1)
