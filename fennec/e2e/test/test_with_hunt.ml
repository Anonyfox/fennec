(* What Fennec has to know of hunt without having it: the part that its helpers are given, and the names in the environment by which
   `fennec test` says where the app is. *)

module D = Fennec_host.Dev_proto
module _ = Fennec_e2e.Make (Hunt)

let%test "the names in the environment" = D.env_test_url = Hunt.App.env_url && D.env_test_endpoints = Hunt.App.env_endpoints

let%test "the endpoint map" =
  let named = [ ("web", "http://localhost:8201"); ("desk", "http://localhost:8202") ] in
  D.encode_endpoints named = Hunt.App.encode_endpoints named

let () = Hunt.main ()
