open Fennec_pulse_sift_ppx_rules

let _ = Collection_deriver.deriver
let () = Ppxlib.Driver.register_transformation "sift" ~impl:App_names.open_ ~intf:App_names.open_intf ~rules:Burrow_ppx_rules.Queries.rules
