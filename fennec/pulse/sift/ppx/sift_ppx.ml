let _ = Collection_deriver.deriver
let () = Ppxlib.Driver.register_transformation "sift" ~rules:Burrow_ppx_rules.Queries.rules
