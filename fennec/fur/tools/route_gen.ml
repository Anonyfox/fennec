(* standalone entry for route_gen.exe — the logic lives in Fennec_fur_tools.Route_gen_lib so the fennec
   CLI can call it too (as `fennec route-gen`, for standalone `fennec new` projects). *)
let () = Fennec_fur_tools.Route_gen_lib.main (Array.to_list Sys.argv)
